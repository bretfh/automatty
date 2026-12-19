"""Linux paired attached-client trial. Isolated daemons, synthetic workers, no model calls."""
import argparse
import json
import math
import os
from pathlib import Path
import pty
import select
import shlex
import statistics
import subprocess
import sys
import tempfile
import termios
import time
import tty

clock = time.monotonic
script = Path(__file__).resolve()


def worker(name):
    tty.setraw(0)
    home = Path.home()
    (home/name).write_text(json.dumps(list(os.get_terminal_size())))
    if name == "front":
        os.write(1, b"FOREGROUND-READY\r\n")
        while key := os.read(0, 1):
            os.write(1, b"\033[H" + key.upper()*6 + b"\r\n")
        return
    if name == "replacement":
        os.write(1, b"HEALTHY-AGAIN\r\n")
    else:
        while not (home/"go").exists():
            time.sleep(.01)
        start = clock()
        for i in range(600):
            os.write(1, b"\r\033[32m%d\033[0m " % i + b"x"*60 + b"\r\n")
            time.sleep(max(0, start+(i+1)/60-clock()))
        (home/(name+".done")).touch()
        if name == "bg0":
            while not (home/"fail").exists():
                time.sleep(.01)
            sys.exit(17)
    os.read(0, 1)


def processes(binary, home):
    result = {}
    for p in Path("/proc").glob("[0-9]*"):
        try:
            if p.joinpath("exe").readlink() != binary:
                continue
            if ("HOME="+str(home)).encode() not in (p/"environ").read_bytes().split(b"\0"):
                continue
            kb = next(int(s.split()[1]) for s in (p/"smaps_rollup").read_text().splitlines()
                      if s.startswith("Pss:"))
            fields = (p/"stat").read_text().rsplit(")", 1)[1].split()
            result[p.name] = (kb, int(fields[11])+int(fields[12]))
        except (OSError, StopIteration):
            continue
    assert len(result) == 2, result
    return result


def trial(binary, kind, home, count):
    herdr = kind == "Herdr"
    for app in ("atty", "herdr"):
        (home/app).mkdir()
    (home/"atty/init.lisp").write_text("(configure :desk t :theme :harbor :check-for-updates nil)\n")
    (home/"herdr/config.toml").write_text(
        'onboarding=false\n[update]\nversion_check=false\nmanifest_check=false\n'
        '[ui]\nsidebar_start_collapsed=true\nsidebar_collapsed_mode="hidden"\n')
    env = dict(PATH=os.environ["PATH"], TERM="xterm-256color", LANG="C.UTF-8",
               HOME=str(home), SHELL="/bin/sh", XDG_CONFIG_HOME=str(home),
               XDG_STATE_HOME=str(home/"state"), XDG_RUNTIME_DIR=str(home),
               HERDR_DISABLE_SOUND="1")

    def cli(*args, check=True):
        return subprocess.run([binary, *args], cwd=home, env=dict(env, HERDR_SESSION="trial"),
                              capture_output=True, timeout=10, check=check).stdout

    def command(name):
        return "exec " + shlex.join([sys.executable, "-B", str(script), "worker", name])

    def spawn(name):
        if herdr:
            tab = json.loads(cli("tab", "create", "--workspace", workspace, "--no-focus"))
            cli("pane", "run", tab["result"]["root_pane"]["pane_id"], command(name))
        else:
            cli("agent", "spawn", "trial", "--new-window", "--", command(name))

    def inventory():
        data = json.loads(cli(*(["pane", "list"] if herdr else ["agent", "list", "--json"])))
        return data["result"]["panes"] if herdr else data

    def drain(duration, marker=None):
        buf = b""
        end = clock()+duration
        while select.select([fd], [], [], max(0, end-clock()))[0]:
            buf = buf[-256:] + os.read(fd, 65536)
            if marker and marker in buf:
                return
            if clock() >= end:
                break
        if marker:
            raise TimeoutError((marker, buf[-200:]))

    def wait(test):
        for _ in range(160):
            if test():
                return
            drain(.04)
        raise TimeoutError(test)

    def echo(n):
        samples = []
        for i in range(n):
            key = bytes([97+i%4])
            start = clock()
            os.write(fd, key)
            drain(3, key.upper()*6)
            samples.append((clock()-start)*1000)
            time.sleep(.035)
        return samples

    pid, fd = pty.fork()
    if not pid:
        os.chdir(home)
        termios.tcsetwinsize(0, (29, 104) if herdr else (32, 104))
        os.execve(binary, [binary]+(["--session"] if herdr else [])+["trial"], env)
    try:
        drain(1.35)
        os.write(fd, (command("front")+"\r").encode())
        drain(6, b"FOREGROUND-READY")
        size = json.loads((home/"front").read_text())
        assert size == [103, 28], (kind, size)
        if herdr:
            workspace = json.loads(cli("workspace", "list"))["result"]["workspaces"][0]["workspace_id"]
        for i in range(count):
            spawn(f"bg{i}")
        wait(lambda: len(list(home.glob("bg*"))) == count)
        drain(.5)
        geometries = [json.loads(f.read_text()) for f in sorted(home.glob("bg*"))]
        assert all(s == size for s in geometries), geometries
        inv = []
        for _ in range(9):
            start = clock()
            panes = inventory()
            inv.append((clock()-start)*1000)
            assert len(panes) == count+1, (len(panes), panes[:1])
        echo(8)
        base = processes(binary, home)
        (home/"go").touch()
        drain(.25)
        samples = echo(120)
        assert not list(home.glob("*.done")), "echo measurements ran beyond load window"
        wait(lambda: len(list(home.glob("*.done"))) == count)
        end = processes(binary, home)
        assert base.keys() == end.keys()
        # The first background worker exits with status 17. Both clients
        # must remain usable. The harness explicitly starts the replacement.
        (home/"fail").touch()
        wait(lambda: len(inventory()) == count)
        echo(4)
        spawn("replacement")
        wait(lambda: (home/"replacement").exists() and len(inventory()) == count+1)
        echo(4)
        return dict(product=kind, foreground=size, background=geometries, workers=count,
                    binary_bytes=binary.stat().st_size, inventory_ms=inv, echo_ms=samples,
                    pss_mib=sum(kb for kb, _ in end.values())/1024,
                    cpu_s=sum(end[k][1]-base[k][1] for k in end)/os.sysconf("SC_CLK_TCK"),
                    recovery="replaced")
    finally:
        cli(*(["session", "stop", "trial"] if herdr else ["stop-server"]), check=False)
        os.close(fd)
        os.waitpid(pid, 0)


def report(path):
    runs = [json.loads(line) for line in path.read_text().splitlines()]
    names = ["Automatty", "Herdr"]
    groups = [[r for r in runs if r["product"] == name] for name in names]
    assert len(groups[0]) == len(groups[1]) > 0
    assert len({(r["workers"], tuple(r["foreground"])) for r in runs}) == 1
    if not all(all(bg == r["foreground"] for bg in r["background"]) for r in runs):
        raise ValueError("Pane sizes differ")

    def color(n, text):
        return f"\033[38;5;{n}m{text}\033[0m" if sys.stdout.isatty() else text

    print()
    print(color(86, "   AUTOMATTY    /    LAB") + color(109, "                                   LINUX   •   PTY"))
    print()
    print("   Typing while " + str(runs[0]["workers"]) + " background jobs stream logs")
    print(color(109, f"   103 × 28 per pane    /    60 lines per second each    /    {len(groups[0])} runs each"))
    print()
    print(color(240, "   " + "─"*70))
    print("   "+f"{'Median of runs':28}"+color(86, f"{'Automatty':>13}")+color(117, f"{'Herdr':>13}"))
    print(color(240, "   " + "─"*70))
    for title, fn, unit in [
            ("Input echo   p50", lambda r: statistics.median(r["echo_ms"]), "ms"),
            ("Input echo   p95", lambda r: sorted(r["echo_ms"])[math.ceil(.95*len(r["echo_ms"]))-1], "ms"),
            ("List panes", lambda r: statistics.median(r["inventory_ms"]), "ms"),
            ("CPU during output", lambda r: r["cpu_s"], "s"),
            ("Client + server PSS", lambda r: r["pss_mib"], "MiB")]:
        values = [statistics.median(map(fn, group)) for group in groups]
        print(f"   {title:28}" + color(86, f"{values[0]:13.2f}") +
              color(117, f"{values[1]:13.2f}") + color(109, "   "+unit))
    assert all(r["recovery"] == "replaced" for r in runs)
    print(color(240, "   " + "─"*70))
    print()
    print(color(121, "   ✓  Both kept accepting input after a worker exited."))
    print(color(109, "      The harness started a replacement in each session."))
    print()


if __name__ == "__main__":
    if sys.argv[1:2] == ["worker"]:
        worker(sys.argv[2])
    elif sys.argv[1:2] == ["report"]:
        report(Path(sys.argv[2]))
    else:
        p = argparse.ArgumentParser(description=__doc__)
        p.add_argument("atty", type=Path)
        p.add_argument("herdr", type=Path)
        p.add_argument("--repeat", type=int, default=2)
        p.add_argument("--jobs", type=int, default=8)
        opt = p.parse_args()
        if opt.jobs < 1 or opt.repeat < 1:
            p.error("positive job and run counts required")
        for i in range(opt.repeat):
            pair = [(opt.atty, "Automatty"), (opt.herdr, "Herdr")]
            for binary, name in pair[::1 if i%2 == 0 else -1]:
                with tempfile.TemporaryDirectory(prefix="pair-") as directory:
                    result = trial(binary.resolve(), name, Path(directory), opt.jobs)
                    print(json.dumps(result), flush=True)
