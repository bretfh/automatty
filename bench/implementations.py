"""Compare two standalone atty executables on Linux. No live user sockets."""
import argparse
import pty
import select
import termios
import tty
import json
import os
from pathlib import Path
import shlex
import statistics
import subprocess
import sys
import tempfile
import time


WARMUP = 10
DEFAULT_SAMPLES = 200


def batch(echo=False, trace=False, samples=DEFAULT_SAMPLES):
    if echo and not Path("first").exists():
        Path("first").touch()
        tty.setraw(0)
        received = []
        os.write(1, b"READY-FOR-ECHO")
        while value := os.read(0, 1):
            if value in (b"a", b"b"):
                if trace:
                    received.append(time.monotonic())
                os.write(1, b"\r" + ("λ" if value == b"a" else "Ж").encode())
                if trace and len(received) == WARMUP + samples:
                    Path("received.tmp").write_text(json.dumps(received))
                    Path("received.tmp").replace("received.json")
        return
    Path(str(os.getpid()) + ".ready").write_text(str(os.get_terminal_size()))
    data = b"".join((b"\033[32m%04d\033[0m  result " + b"x"*52 + b"\n") % i
                    for i in range(2000))
    while not Path("go").exists():
        time.sleep(.01)
    if echo:
        for line in data.splitlines():
            os.write(1, line + b"\n")
            time.sleep(.016)
    os.write(1, data + b"BATCH-FINISHED\n")
    time.sleep(180)


def echo_trial(exe, root, env, count, trace_echo, sample_count):
    master, slave = pty.openpty()
    termios.tcsetwinsize(slave, (44, 120))
    client = subprocess.Popen([exe, "attach", "work"], cwd=root, env=env, stdin=slave,
                              stdout=slave, stderr=slave)
    os.close(slave)

    def expect(marker):
        data = b""
        deadline = time.monotonic()+5
        while marker not in data:
            if time.monotonic() > deadline or not select.select([master], [], [], 5)[0]:
                raise RuntimeError(data[-160:])
            data += os.read(master, 65536)

    try:
        expect(b"READY-FOR-ECHO")
        (root/"go").touch()
        samples = []
        trace = []
        origin = previous = time.monotonic()
        for i in range(WARMUP + sample_count):
            start = time.monotonic()
            os.write(master, (b"a", b"b")[i % 2])
            if trace_echo:
                written = time.monotonic()
            expect(("λ", "Ж")[i % 2].encode())
            end = time.monotonic()
            samples.append((end - start)*1000)
            if trace_echo:
                # Keep the trace in memory so disk writes cannot delay the next key.
                trace.append(dict(index=i, warmup=i < WARMUP, start_ms=round((start-origin)*1000, 3),
                                  gap_ms=round((start-previous)*1000, 3),
                                  write_ms=round((written-start)*1000, 3),
                                  reply_ms=round((end-written)*1000, 3),
                                  echo_ms=round(samples[-1], 3)))
                previous = end
            time.sleep(.012)
        latency = sorted(samples[WARMUP:])
        report = dict(binary=exe.name, panes=count, samples=sample_count,
                      echo_ms_p50_p95_p99_max=[round(latency[(len(latency)*p-1)//100], 3)
                                               for p in (50, 95, 99, 100)])
        if trace_echo:
            # Both PTYs share the same monotonic clock. Split slow echoes at
            # the child read, after the timed loop and before closing the PTY.
            path = root/"received.json"
            deadline = time.monotonic() + 3
            while not path.exists():
                if time.monotonic() >= deadline:
                    raise TimeoutError("missing child echo trace")
                time.sleep(.01)
            received = json.loads(path.read_text())
            assert len(received) == len(trace)
            for row, at in zip(trace, received):
                forward = (at - origin)*1000 - row["start_ms"]
                row["to_child_ms"] = round(forward, 3)
                row["from_child_ms"] = round(row["echo_ms"] - forward, 3)
            report["echo_trace"] = trace
        print(json.dumps(report), flush=True)
    finally:
        os.close(master)
        if client.poll() is None:
            client.terminate()
            client.wait(5)


def trial(exe, count, small, echo, trace_echo=False, stream=False, samples=DEFAULT_SAMPLES):
    with tempfile.TemporaryDirectory(prefix="atty-bench-") as home:
        root = Path(home)
        env = dict(PATH=os.environ["PATH"], HOME=home, SHELL="/bin/sh",
                   LANG="C.UTF-8", TERM="xterm-256color", XDG_RUNTIME_DIR=home,
                   XDG_CONFIG_HOME=home+"/config", XDG_STATE_HOME=home+"/state")
        if small:
            env["ATTY_SMALL_PAGES"] = "1"
        (root/"config/atty").mkdir(parents=True)
        (root/"config/atty/init.lisp").write_text("(configure :desk t :check-for-updates nil)\n")
        job = root/"job"
        mode = "trace" if trace_echo else "echo" if echo else "batch"
        job.write_text("#!/bin/sh\nexec " + shlex.join([sys.executable, str(Path(__file__).resolve()), mode, str(samples)]) + "\n")
        job.chmod(0o700)

        def cli(*args):
            return subprocess.check_output([exe, *args], env=env, cwd=home, timeout=15)

        start = time.monotonic()
        diagnostics = root/"server.log"
        with diagnostics.open("wb") as log:
            server = subprocess.Popen([exe, "serve", "work", str(job), "44", "120"],
                                      env=env, cwd=home, stdin=subprocess.DEVNULL,
                                      stdout=subprocess.DEVNULL, stderr=log)
        proc = Path("/proc") / str(server.pid)

        def cpu():
            return sum(map(int, (proc/"stat").read_text().split()[13:15])) / os.sysconf("SC_CLK_TCK")

        def memory():
            values = {line.split(":")[0]: int(line.split()[1]) for line in
                      (proc/"smaps_rollup").read_text().splitlines()[1:]}
            return [round(values[key]/1024, 2) for key in ("Pss", "Rss")]

        def wait(test):
            deadline = time.monotonic() + 45
            while not test():
                if time.monotonic() > deadline or server.poll() is not None:
                    raise RuntimeError("Server failed to complete workload")
                time.sleep(.01)

        try:
            wait(lambda: (root/"atty/default").is_socket())
            startup = time.monotonic() - start
            if echo:
                wait(lambda: (root/"first").exists())
            for _ in range(count-1):
                cli("agent", "spawn", "work", "--new-window", "--", str(job))
            wait(lambda: len(list(root.glob("*.ready"))) == count-int(echo))
            time.sleep(1)
            if echo:
                return echo_trial(exe, root, env, count, trace_echo, samples)
            sizes = {p.read_text() for p in root.glob("*.ready")}
            assert sizes == {"os.terminal_size(columns=119, lines=40)"}, sizes
            base = memory()
            inventory = []
            for _ in range(9):
                before = time.monotonic()
                data = cli("agent", "list", "--json")
                inventory.append((time.monotonic() - before) * 1000)
                panes = json.loads(data)
                assert len(panes) == count
            stream_ms = []
            if stream:
                with subprocess.Popen([exe, "agent", "list", "--json", "--stream"], cwd=root, env=env,
                                      stdin=subprocess.PIPE, stdout=subprocess.PIPE) as live:
                    for index in range(10):
                        before = time.monotonic()
                        live.stdin.write(b"\n")
                        live.stdin.flush()
                        assert select.select([live.stdout], [], [], 5)[0], "no inventory reply"
                        reply = live.stdout.readline()
                        elapsed = (time.monotonic() - before) * 1000
                        assert [p["id"] for p in json.loads(reply)] == [p["id"] for p in panes]
                        if index:
                            stream_ms.append(elapsed)
                    live.stdin.close()
                    assert live.wait(5) == 0
            before = cpu()
            time.sleep(2)
            idle = cpu() - before
            before = cpu()
            (root/"go").touch()
            time.sleep(10)
            burst_cpu = cpu() - before
            end = memory()
            for pane in panes:
                assert b"BATCH-FINISHED" in cli("read-pane", pane["address"], "4"), pane["address"]
            before = time.monotonic()
            cli("stop-server")
            server.wait(60)
            shutdown = time.monotonic() - before
            print(json.dumps(dict(binary=exe.name, panes=count, bytes=exe.stat().st_size,
                                  startup_ms=round(startup*1000, 1), inventory_ms=round(statistics.median(inventory), 2),
                                  base_pss_rss_mib=base, end_pss_rss_mib=end,
                                  stream_ms=round(statistics.median(stream_ms), 3) if stream_ms else None,
                                  idle_cpu_pct=round(idle*50, 2), shutdown_s=round(shutdown, 2),
                                  burst_cpu_seconds=round(burst_cpu, 3))), flush=True)
        finally:
            try:
                if server.poll() is None:
                    cli("stop-server")
                    server.wait(30)
            finally:
                if server.poll() is None:
                    server.terminate()
                    server.wait(30)
            errors = diagnostics.read_text(errors="replace")
            if server.returncode or "was not written" in errors or "save failed" in errors:
                raise RuntimeError(f"benchmark server exited {server.returncode}: {errors[-1200:]}")
            if errors:
                print(errors, file=sys.stderr, end="")


if __name__ == "__main__":
    if sys.argv[1:2] in (["echo"], ["trace"], ["batch"]) and len(sys.argv) in (2, 3):
        batch(sys.argv[1] != "batch", sys.argv[1] == "trace",
              int(sys.argv[2]) if len(sys.argv) == 3 else DEFAULT_SAMPLES)
    else:
        parser = argparse.ArgumentParser(description=__doc__)
        parser.add_argument("executables", nargs="+", type=Path)
        parser.add_argument("--panes", nargs="+", type=int, default=[1, 16, 40])
        parser.add_argument("--repeat", type=int, default=1)
        parser.add_argument("--echo", action="store_true", help="measure attached prompt echo instead of bursts")
        parser.add_argument("--trace-echo", action="store_true",
                            help="trace per-key timing, including delivery to the child and the return trip")
        parser.add_argument("--samples", type=int, default=DEFAULT_SAMPLES,
                            help="timed echo replies per trial, after warmup (default 200)")
        parser.add_argument("--stream", action="store_true", help="also time repeated inventories on one connection")
        parser.add_argument("--small-pages", action="store_true")
        args = parser.parse_args()
        if args.samples < 1 or args.repeat < 1:
            parser.error("samples and repeat must be positive")
        for n in args.panes:
            for i in range(args.repeat):
                for binary in args.executables[::(-1 if i % 2 else 1)]:
                    trial(binary.resolve(), n, args.small_pages, args.echo or args.trace_echo, args.trace_echo, args.stream, args.samples)
