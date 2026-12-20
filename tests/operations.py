"""Real Desk input and two local daemons in an isolated release exercise."""
from contextlib import contextmanager
import json
import os
from pathlib import Path
import pty
import select
import subprocess
import sys
import termios
import time
from pty_client import wait_for_exit

sys.path.insert(0, str(Path(__file__).resolve().parents[1]/"tools"))
from lab import lab


@contextmanager
def terminal(*args):
    fd, slave = pty.openpty()
    termios.tcsetwinsize(slave, (30, 140))
    proc = subprocess.Popen([binary, *args], env=env, cwd=root,
                            stdin=slave, stdout=slave, stderr=slave)
    os.close(slave)

    def exchange(keys, *markers):
        if keys:
            os.write(fd, keys)
        data = b""
        deadline = time.monotonic()+7
        while not all(m.encode() in data for m in markers):
            if time.monotonic() > deadline or not select.select([fd], [], [], 7)[0]:
                raise AssertionError((args, markers, data[-800:]))
            data += os.read(fd, 65536)
        return data

    try:
        yield exchange
        wait_for_exit(fd, proc, 10)
    finally:
        os.close(fd)
        if proc.poll() is None:
            proc.terminate()
            proc.wait(6)


binary = str(Path(sys.argv[1]).resolve())
with lab(binary) as (root, env, cli):
    with terminal("-L", "west", "attach", "checkout") as send:
        send(None, "Preflight", "Canary")
        send(b"\x02h", "Review a request", "RELATED")
        send(b"desk", "On this server", "Default")
        send(b"\x15", "Review a request")
        send(b"\x1b[<65;35;6M", "workspace ops deploy")
        send(b"\r", "Back")
        send(b"1", "split-right")
        send(b"\x1b[D", "workspace ops deploy")
        send(b"\x1b", "Preflight")
        print("Guide search, settings, wheel, links and back navigation passed", flush=True)
        # Only the Linux inspector samples the pane leader through /proc.
        send(b"\x02e", "STATE SOURCE", "MiB RSS" if sys.platform == "linux" else "PID ")
        send(b"\x02e", "Zoom")
        send(b"\x02S", "servers", "Traffic bot", "Release bot")
        send(b"w", "Enter Review", "Expand checkout", "Shift gateway")
        send(b"\r", "Review queue", "oldest first", "Do you want to proceed?")
        # A paste containing a choice and Return cannot approve anything.
        # Read and the deliberate choice after it still have to work.
        send(b"\033[20")
        time.sleep(.02)
        send(b"0~1\r\033[201~r", "Do you want to proceed?")
        assert not list(root.glob("*.choice"))
        send(b" ")  # Dismiss Read. The unchanged queue title need not repaint.
        send(b"2", "Send 2")
        assert not list(root.glob("*.choice"))
        send(b"\r", "nothing needs you")
        send(b"\x1b", "Decision recorded")
        send(b"\x02d", "servers", "Enter Review")
        # Servers also lists both pane names. Wait for the workspace's
        # Zoom control before sending another key, even on short PTY reads.
        send(b"q", "Preflight", "Canary", "Zoom")
        send(b"\x02S", "q Back to checkout", "servers")
        send(b"\x1b", "Preflight", "Canary", "Zoom")
        send(b"\x02d")
    choices = list(root.glob("*.choice"))
    assert len(choices) == 1 and choices[0].read_bytes() == b"2", choices
    pending = json.loads(cli("agent", "list", "--all-servers", "--blocked", "--json"))
    assert len(pending) == 1
    assert pending[0]["server"] == ("east" if choices[0].stem == "promote" else "west")
    print("Cross-server review, inspection, staged input and return passed", flush=True)
    for name, count in [("dev", 3), ("ops", 4), ("minimal", 1), ("agents", 3)]:
        def inventory():
            return json.loads(cli("-L", "west", "agent", "list", "--session", name, "--json"))

        for attempt in range(2):
            with terminal("-L", "west", "workspace", name) as send:
                send(None, "Menu", "Zoom")
                send(b"\x02d")
            ids = [r["id"] for r in inventory()]
            assert len(ids) == count, (name, ids)
            if attempt:
                assert ids == before
            before = ids
    print("Four templates reopened with their original pane IDs")

    # Even an invocation that initially created a workspace must not
    # recreate a session closed by another client while Servers was open.
    with terminal("-L", "west", "workspace", "minimal", "temporary") as send:
        send(None, "Zoom")
        send(b"\x02S", "q Back to temporary")
        cli("-L", "west", "close-session", "temporary")
        send(b"q", "Original pane unavailable", "q Quit")
        assert b"temporary" not in cli("-L", "west", "list")
        send(b"q")
    print("Back refused a closed origin without creating a replacement")

# Staging on a healthy daemon survives replacement of the other daemon.
# Replacing the owner clears the choice, even when it repeats the question.
with lab(binary) as (root, env, cli):
    with terminal("servers", "--waiting") as send:
        send(None, "Expand checkout", "Shift gateway", "Stage")
        staged = send(b"\033[200~1\r\033[201~2", "Enter Send 2", "Staged on")
        assert not list(root.glob("*.choice"))
        owner = "west" if b"Staged on west" in staged else "east"
        assert ("Staged on " + owner).encode() in staged
        other = "east" if owner == "west" else "west"
        cli("-L", other, "restart-server")
        time.sleep(1.5)
        assert not list(root.glob("*.choice"))
        send(b"\r", "Answer sent")
        for _ in range(100):
            if list(root.glob("*.choice")):
                break
            time.sleep(.02)
        choices = list(root.glob("*.choice"))
        assert len(choices) == 1 and choices[0].read_bytes() == b"2", choices
        assert choices[0].stem == ("promote" if owner == "west" else "route"), choices
        time.sleep(1.5)
        send(b"j")
        send(b"2", "Enter Send 2")
        cli("-L", other, "restart-server")
        send(None, "Staged answer cleared")
        send(b"\r")
        time.sleep(.3)
        assert list(root.glob("*.choice")) == choices
        send(b"q")
    # Reopen the directory after the owner restarts. Follow the remaining
    # question to the original pane and return without answering it.
    with terminal("servers", "--waiting") as send:
        send(None, "Enter Review", "Expand checkout" if other == "west" else "Shift gateway")
        send(b"\r", "Review queue", "Do you want to proceed?")
        send(b"o", "Zoom")
        send(b"\x02d", "servers", "Enter Review", "q Quit")
        send(b"q")
    assert list(root.glob("*.choice")) == choices
    print("Reconnect, direct review, stale cancellation and reattach after restart passed")

if "--aws" in sys.argv:
    with lab(binary, cloud=True) as (root, env, cli):
        with terminal("-L", "west", "attach", "receipts") as send:
            send(None, "found 4", "duplicate receipt")
            send(b"\x02N", "Use the order ID")
            send(b"1", "Send 1")
            assert not (root/"fixed.json").exists()
            send(b"\r", "nothing needs you")
            send(b"\x1b", "Verified")
            # A diff can reuse the first digit of an old delivery ID and
            # send only "042.json". Inspect the complete pane for all keys.
            for _ in range(100):
                receipts = cli("-L", "west", "read-pane", "receipts:1.2")
                if all(key in receipts for key in (b"1041.json", b"1042.json", b"1043.json")):
                    break
                time.sleep(.05)
            else:
                raise AssertionError(receipts[-800:])
            send(b"\x02d")
        with terminal("servers", "--waiting") as send:
            send(None, "Replay the batch")
            send(b"\r", "Review queue", "Replay the batch")
            send(b"1", "Send 1")
            send(b"\r", "nothing needs you")
            send(b"\x1b", "Decision recorded")
            send(b"\x02d", "servers")
            send(b"q")
        for _ in range(100):
            if (root/"replay.json").exists():
                break
            time.sleep(.05)
        for prefix, expected in [("baseline", 4), ("fixed", 3), ("replay", 3)]:
            data = json.loads((root/(prefix+".json")).read_text())
            assert len(data["keys"]) == expected and data["queued"] == 0
            assert sorted(data["events"]) == [1041, 1042, 1042, 1043]
        print("MiniStack SQS deliveries and S3 receipt counts passed before and after review and replay")
