"""Exercise the packaged client, independent daemons and real PTYs."""
import json
import os
from pathlib import Path
import shlex
import socket
import subprocess
import sys
import tempfile
import time
import tty


def wait(test):
    for _ in range(250):
        if test():
            return
        time.sleep(0.02)
    raise TimeoutError(test)


def child():
    tty.setraw(0)
    Path("id").write_text(os.environ["ATTY_PANE_ID"])
    wait(Path("rename").exists)
    subprocess.run([sys.argv[2], "rename-pane", "self"], check=True)
    # A different server may have the same numeric id.
    other = subprocess.run([sys.argv[2], "-L", "right", "agent", "signal", "blocked"],
                           capture_output=True, timeout=5)
    assert other.returncode != 0
    subprocess.run([sys.argv[2], "agent", "signal", "blocked"], check=True,
                   capture_output=True, timeout=5)
    wait(Path("continue").exists)
    subprocess.run([sys.argv[2], "agent", "signal", "idle"], check=True,
                   capture_output=True, timeout=5)
    with open("bytes", "wb", buffering=0) as out:
        while data := os.read(0, 4096):
            out.write(data)


def check(binary, root):
    env = dict(PATH=os.environ["PATH"], TERM="xterm-256color", LANG="C.UTF-8",
               HOME=str(root), SHELL="/bin/sh", XDG_CONFIG_HOME=str(root / "config"),
               XDG_STATE_HOME=str(root / "state"), XDG_RUNTIME_DIR=str(root))
    config = root / "config/atty"
    config.mkdir(parents=True)
    (config / "init.lisp").write_text("(configure :check-for-updates nil)\n")

    def run(*args, server="left", success=True):
        result = subprocess.run([binary, "-L", server, *args], cwd=root, env=env,
                                capture_output=True, timeout=10, check=success)
        return result.stdout

    def rows(*args):
        return json.loads(run("agent", "list", "--json", *args))

    try:
        spawn = ("agent", "spawn", "demo")
        run(*spawn, "--name", "first", "--", "while [ ! -f finish ]; do sleep .05; done")
        command = shlex.join([sys.executable, str(Path(__file__).resolve()), "child", binary])
        run(*spawn, "--name", "second", "--new-window", "--", "exec " + command)
        run(*spawn, "--name", "third", "--new-window", "--", "sleep 60")
        run(*spawn, "--name", "peer", "--", "sleep 60", server="right")
        run("agent", "spawn", "hidden", "--", "sleep 60", server="right")
        inventory = rows("--all-servers")
        assert len(inventory) == 5, inventory
        assert [r["server"] for r in inventory] == ["left"] * 3 + ["right"] * 2
        assert len(rows("--all-servers", "--session", "demo")) == 4
        assert rows("--all-servers", "--blocked") == []
        assert all(r["known"] is False for r in inventory)
        assert all(r["state_source"] == "activity" for r in inventory)
        # A stale socket must not silently disappear from a fleet query.
        with socket.socket(socket.AF_UNIX) as stale:
            stale.bind(str(root / "atty/unreachable"))
            result = subprocess.run([binary, "agent", "list", "--all-servers", "--json"],
                                    env=env, capture_output=True, timeout=10)
            assert result.returncode == 1 and b"unreachable" in result.stderr
            assert len(json.loads(result.stdout)) == 5
        print("Two servers, three sessions, filters and partial failure passed")
        wait((root / "id").exists)
        (root / "finish").touch()
        wait(lambda: len(rows()) == 2)
        run("rename", "demo", "renamed")
        (root / "rename").touch()
        wait(lambda: len(rows("--blocked")) == 1)
        blocked = rows("--blocked")[0]
        assert (blocked["session"], blocked["name"], blocked["state_source"]) == (
            "renamed", "self", "signal")
        (root / "continue").touch()
        out = root / "bytes"
        wait(out.exists)
        wait(lambda: not rows("--blocked"))
        target = int((root / "id").read_text())
        assert {r["name"] for r in rows()} == {"self", "third"}
        assert next(r for r in rows() if r["id"] == target)["name"] == "self"
        print("Identity across renumber, rename, signals and server selection passed")
        address = f":{target}"
        expected = b""
        for command, text, suffix in [("prompt", "café", "\r"), ("prompt", "你好 🦊", "\r"),
                                       ("say", "λ", ""), ("prompt", "été" * 4000, "\r")]:
            run("agent", command, address, text)
            expected += (text + suffix).encode()
            wait(lambda: out.stat().st_size >= len(expected))
            assert out.read_bytes() == expected
        print("UTF-8 prompt, raw text and large PTY write passed")
    finally:
        for server in ("left", "right"):
            run("stop-server", server=server, success=False)


if __name__ == "__main__":
    if sys.argv[1] == "child":
        child()
    else:
        with tempfile.TemporaryDirectory(prefix="atty-", dir="/tmp") as directory:
            check(str(Path(sys.argv[1]).resolve()), Path(directory))
