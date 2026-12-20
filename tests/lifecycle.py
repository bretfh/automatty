"""Smoke-test declared sessions, init reload and restart on standalone builds."""
import json
import os
from pathlib import Path
import pty
import select
import subprocess
import termios
import sys
import tempfile
import time
from pty_client import wait_for_exit


def check(exe, home, successor):
    env = dict(HOME=str(home), XDG_RUNTIME_DIR=str(home), XDG_CONFIG_HOME=str(home/"config"),
               XDG_STATE_HOME=str(home/"state"), SHELL="/bin/sh", TERM="xterm-256color",
               LANG="C.UTF-8", PATH=os.environ["PATH"])

    def run(*args):
        return subprocess.check_output([exe, "-L", "lab", *args], env=env, cwd=home, timeout=20)

    def rows():
        return json.loads(run("agent", "list", "--json"))

    init = home/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)

    def attach(*steps):
        master, slave = pty.openpty()
        termios.tcsetwinsize(slave, (28, 144))
        client = subprocess.Popen([exe, "-L", "lab", "attach", "one"], cwd=home, env=env,
                                  stdin=slave, stdout=slave, stderr=slave)
        os.close(slave)

        def see(marker):
            data = b""
            end = time.monotonic()+6
            while marker not in data:
                if time.monotonic() > end or not select.select([master], [], [], 6)[0]:
                    raise AssertionError((marker, data[-300:]))
                data += os.read(master, 65536)

        try:
            see(b"SESSIONS")
            os.write(master, b"\x02m")
            see(b"Quick actions")
            os.write(master, b"\x1b[C")
            see(b"Attached clients")
            os.write(master, b"\x07")
            see(b"Split")
            # The shell can echo one line across several cursor-positioned
            # frames. Check the composed pane while draining client output.
            for typing, expected in steps:
                os.write(master, typing)
                deadline = time.monotonic() + 6
                while True:
                    if select.select([master], [], [], .05)[0]:
                        os.read(master, 65536)
                    screen = run("read-pane", "one:1.1")
                    if expected in screen:
                        break
                    if time.monotonic() >= deadline:
                        raise AssertionError((expected, screen[-500:]))
            os.write(master, b"\x02d")
            wait_for_exit(master, client, 8)
        finally:
            os.close(master)
            if client.poll() is None:
                client.terminate()
                client.wait(6)

    def configure(names):
        sessions = "\n".join(f'(session "{name}" (window "shell" (pane "echo $$ >> {home}/{name}.pid && exec /bin/sh -i")))' for name in names)
        init.write_text(f"(configure :desk t :theme :harbor :check-for-updates nil)\n(defserver lab :directory \"{home}/\" {sessions})\n")

    try:
        configure(["one"])
        run("start")
        before = rows()
        assert [r["session"] for r in before] == ["one"], before
        assert before[0]["origin"] == "new"
        cursor = json.loads(run("agent", "events"))["cursor"]
        configure(["one", "two"])
        run("reload-init")
        updated = rows()
        assert sorted(r["session"] for r in updated) == ["one", "two"], updated
        assert all(r["generation"] == before[0]["generation"] for r in updated)
        files = [home/(name+".pid") for name in ("one", "two")]
        for _ in range(100):
            if all(p.exists() and p.stat().st_size for p in files):
                break
            time.sleep(.02)
        pids = [int(p.read_text()) for p in files]
        glyphs = "é 👩🏽‍💻 🏳️‍🌈漢字".encode()
        # Generate the Unicode on the PTY, independently of the shell's
        # line editor and the host's keyboard input method.
        (home / "glyphs").write_bytes(glyphs + b"\n")
        attach((b"cat glyphs\r", glyphs), (b"echo retain", b"echo retain"), (b"ed", b"echo retained"))
        assert glyphs in run("read-pane", "one:1.1", "--plain")
        # Request a restart from the successor executable. Keep using
        # the original client to prove that the daemon changed runtime.
        successor_info = subprocess.check_output(
            [successor, "-L", "lab", "version"], env=env, cwd=home, timeout=10)
        runtime = successor_info.splitlines()[0].split(b", ", 1)[1].split()[0]
        subprocess.check_call([successor, "-L", "lab", "restart-server"],
                              env=env, cwd=home, timeout=30)
        assert glyphs in run("read-pane", "one:1.1")
        assert glyphs in run("read-pane", "one:1.1", "--plain")
        server_info = run("version").splitlines()[1]
        assert server_info.startswith(b"server lab ") and server_info.endswith(
            b"(" + runtime + b")"), (server_info, successor_info)
        attach((b"-input > result; echo done-$((12+30))\r", b"done-42"))
        assert (home/"result").read_text().strip() == "retained-input"
        assert json.loads(run("agent", "events", "--after", cursor))["gap"] == "restart"
        after = rows()
        assert all(r["origin"] == "live-handoff" for r in after)
        assert sorted(r["session"] for r in after) == ["one", "two"], after
        assert all(r["generation"] != before[0]["generation"] for r in after)
        time.sleep(.25)
        for pid, path in zip(pids, files):
            os.kill(pid, 0)
            assert path.read_text().splitlines() == [str(pid)]
        print("Declared sessions, init reload, detach, Unicode readback, unfinished shell input and live PTY handoff passed")
    finally:
        if (home/"atty/lab").is_socket():
            run("stop-server")
        log = home/"atty/lab.log"
        if log.exists() and log.stat().st_size:
            print(log.read_text(errors="replace")[-1200:], file=sys.stderr)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-init-") as tmp:
        check(str(Path(sys.argv[1]).resolve()), Path(tmp), str(Path(sys.argv[-1]).resolve()))
