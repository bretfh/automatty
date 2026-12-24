"""Exercise the packaged client, independent daemons and real PTYs."""
import json
import os
from pathlib import Path
import select
import shlex
import socket
import subprocess
import sys
import tempfile
import time
import threading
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


def dialog():
    """Keep the question visible after input to exercise concurrent clients."""
    tty.setraw(0)
    screen = ("\033]0;✳ Claude Code\007\033[2J\033[H"
              "─────────────────────\r\n Bash command\r\n"
              " Do you want to proceed?\r\n ❯ 1. Yes\r\n   2. No\r\n"
              " Esc to cancel\r\n").encode()
    if "change-filename" in sys.argv:
        screen = screen.replace(b" Bash command\r\n", b" Bash command\r\n\r\n cat cafe.txt\r\n\r\n")
    os.write(1, screen)
    with open("answers", "wb", buffering=0) as out:
        if "change-filename" in sys.argv:
            wait(Path("change").exists)
            # Update just the command row without dismissing the question.
            revised = "cat cafe\u0301.txt".encode()
            os.write(1, b"\033[4;1H " + revised)
            screen = screen.replace(b"cat cafe.txt", revised)  # Repeat the identical prompt below.
        out.write(os.read(0, 1))
        wait(Path("dismiss").exists)
        os.write(1, b"\033[2J\033[Hdone")
        wait(Path("repeat").exists)
        os.write(1, screen)
        while data := os.read(0, 128):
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
        generations = {r["server"]: r["generation"] for r in inventory}
        assert all(generations.values()) and len(set(generations.values())) == 2
        assert all(r["generation"] == generations[r["server"]] for r in inventory)
        assert len(rows("--all-servers", "--session", "demo")) == 4
        assert rows("--all-servers", "--blocked") == []
        assert all(r["known"] is False for r in inventory)
        assert all(r["state_source"] == "activity" for r in inventory)
        sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "examples"))
        from inventory import Inventory
        for error in (TimeoutError, InterruptedError):
            with Inventory("right", binary=binary, env=env, cwd=root) as stream:
                assert len(stream.read()) == 2
                assert [r["id"] for r in stream.read()] == [r["id"] for r in inventory[3:]]
                event = threading.Event()
                if error is InterruptedError:
                    event.set()
                try:
                    stream.read(timeout=0 if error is TimeoutError else 5, cancel=event)
                except error:
                    assert stream.process is None
                else:
                    raise AssertionError("interruption ignored")
        # A stale socket must not silently disappear from a fleet query.
        with socket.socket(socket.AF_UNIX) as stale:
            stale.bind(str(root / "atty/unreachable"))
            result = subprocess.run([binary, "agent", "list", "--all-servers", "--json"],
                                    env=env, capture_output=True, timeout=10)
            assert result.returncode == 1 and b"unreachable" in result.stderr
            assert len(json.loads(result.stdout)) == 5
        # Two nonresponding daemons must not cost two sequential 3s waits.
        with socket.socket(socket.AF_UNIX) as a, socket.socket(socket.AF_UNIX) as b:
            for s, name in ((a, "stalled-a"), (b, "stalled-b")):
                s.bind(str(root / "atty" / name))
                s.listen()
            result = subprocess.run([binary, "-L", "left", "agent", "list", "--all-servers", "--json"],
                                    env=env, capture_output=True, timeout=5)
            assert result.returncode == 1 and len(json.loads(result.stdout)) == 5
            assert b"stalled-a" in result.stderr and b"stalled-b" in result.stderr
        print("Two servers, three sessions, filters, stalled sockets and partial failure passed")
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

        cmd = shlex.join([sys.executable, str(Path(__file__).resolve()), "dialog", "change-filename"])
        run("agent", "spawn", "ask", "--new-window", "--", "exec " + cmd)

        def question():
            current = rows("--session", "ask", "--blocked")
            return current[0]["question_id"] if current else None

        wait(question)
        original = rows("--session", "ask", "--blocked")[0]
        assert original["asks"]["detail"] == ["cat cafe.txt"], original
        wait((root / "answers").exists)
        (root / "change").touch()
        wait(lambda: any(r["asks"] and r["asks"]["detail"] == ["cat cafe\u0301.txt"]
                         for r in rows("--session", "ask", "--blocked")))
        changed = rows("--session", "ask", "--blocked")[0]
        assert changed["question_id"] and changed["question_id"] != original["question_id"]
        refused = subprocess.run([binary, "-L", "left", "agent", "answer", f":{original['id']}",
                                  "1", "--question", original["question_id"]],
                                 cwd=root, env=env, timeout=5, capture_output=True)
        assert refused.returncode == 3 and (root / "answers").read_bytes() == b"", refused
        print("Changing only an accent invalidated the approval before delivery")
        address = f":{changed['id']}"
        private = root / "pane.sexp"
        run("agent", "snapshot", address, str(private), "--no-redact")
        assert private.stat().st_mode & 0o777 == 0o600
        assert "cat cafe" in private.read_text()
        rejected = subprocess.run([binary, "-L", "left", "agent", "snapshot", address, str(private),
                                   "--redact"], cwd=root, env=env, capture_output=True, timeout=5)
        assert rejected.returncode and "cat cafe" in private.read_text()
        masked = run("agent", "snapshot", address).decode()
        assert "cat cafe" in run("agent", "snapshot", address, "--no-redact").decode()
        for flags in (["--redact", "--no-redact"], ["--no-redact", "--unknown"]):
            conflict = subprocess.run([binary, "-L", "left", "agent", "snapshot", address, *flags],
                                      cwd=root, env=env, capture_output=True, timeout=5)
            assert conflict.returncode and not conflict.stdout
        safe = root / "safe.sexp"
        run("agent", "snapshot", address, str(safe))
        assert safe.stat().st_mode & 0o777 == 0o600
        for capture in (safe.read_text(), run("agent", "snapshot", address, "--redact").decode()):
            assert "cat cafe" not in capture and "Claude Code" not in capture and "·" in capture
            assert "\u0301" not in capture and ":SNAPSHOT" in capture
        assert "cat cafe" not in masked and "Claude Code" not in masked and "·" in masked
        assert "\u0301" not in masked and ":SNAPSHOT" in masked
        assert not (root / "state/atty/unrecognized").exists()
        first = changed["question_id"]
        initial = json.loads(run("agent", "events"))
        assert initial["gap"] is None
        assert any(e["question_id"] == first for e in initial["events"]), initial
        assert all(e["seq"] == i for i, e in enumerate(initial["events"], 1))
        # The deliberately dead sockets above are still present. A
        # partial inventory can show an actionable row on a healthy peer.
        snapshot = subprocess.run([binary, "agent", "list", "--all-servers", "--blocked", "--json"],
                                  cwd=root, env=env, capture_output=True, timeout=10)
        assert snapshot.returncode == 1 and b"unreachable" in snapshot.stderr, snapshot
        pending = json.loads(snapshot.stdout)
        assert len(pending) == 1 and pending[0]["question_id"] == first, pending
        target = pending[0]
        assert target["server"] == "left" and target["session"] == "ask", target
        address = f":{target['id']}"
        args = [binary, "-L", target["server"], "agent", "answer", address, "1", "--question"]
        clients = [subprocess.Popen([*args, first], cwd=root, env=env,
                                    stdout=subprocess.PIPE, stderr=subprocess.PIPE)
                   for _ in range(2)]
        results = [p.communicate(timeout=5) for p in clients]
        assert sorted(p.returncode for p in clients) == [0, 3], results
        answers = root / "answers"
        wait(lambda: answers.read_bytes() == b"1")
        with subprocess.Popen([binary, "-L", "left", "agent", "events",
                               "--after", initial["cursor"], "--follow"],
                              cwd=root, env=env, stdout=subprocess.PIPE) as follower:
            def next_page():
                assert select.select([follower.stdout], [], [], 5)[0], "no event page"
                return json.loads(follower.stdout.readline())

            try:
                assert next_page()["cursor"] == initial["cursor"]
                (root / "dismiss").touch()
                wait(lambda: question() is None)
                wait(lambda: any(r["state_source"] == "unrecognized" for r in rows("--session", "ask")))
                assert not (root / "state/atty/unrecognized").exists()
                changed = next_page()
                assert changed["gap"] is None and changed["cursor"] != initial["cursor"]
                assert any(e["id"] == target["id"] for e in changed["events"])
            finally:
                follower.terminate()
                follower.wait(timeout=5)
        (root / "repeat").touch()
        wait(question)
        again = question()
        assert again != first
        replay = json.loads(run("agent", "events", "--after", initial["cursor"]))
        assert replay["gap"] is None
        assert replay["events"][0]["seq"] == initial["events"][-1]["seq"] + 1
        assert any(e["question_id"] == again for e in replay["events"])
        assert all(e["question_id"] != first for e in replay["events"])
        assert json.loads(run("agent", "events", "--after", initial["cursor"], server="right"))["gap"] == "restart"
        with (root/"history").open("x+") as output:
            page = Inventory("left", binary=binary, env=env, cwd=root).record(output, initial["cursor"])
            output.seek(0)
            assert json.load(output) == page and page["cursor"] == replay["cursor"]
            assert not any("prompt" in event or "asks" in event for event in page["events"])
        stale = subprocess.run([*args, first], cwd=root, env=env, timeout=5, capture_output=True)
        assert stale.returncode == 3, stale
        run("agent", "answer", address, "2", "--question", again, server=target["server"])
        wait(lambda: answers.stat().st_size >= 2)
        assert answers.read_bytes() == b"12"
        print("Racing answers and a repeated identical question passed")
    finally:
        for server in ("left", "right"):
            run("stop-server", server=server, success=False)


if __name__ == "__main__":
    if sys.argv[1] == "child":
        child()
    elif sys.argv[1] == "dialog":
        dialog()
    else:
        with tempfile.TemporaryDirectory(prefix="atty-", dir="/tmp") as directory:
            check(str(Path(sys.argv[1]).resolve()), Path(directory))
