"""Exercise the client directory in a real PTY, with a local SSH stand-in."""
import fcntl
import json
import os
from pathlib import Path
import pty
import select
import signal
import shlex
import socket
import struct
import subprocess
import sys
import tempfile
import termios
import time


def forward():
    # Serve one UNIX connection at a time, as a real -L local:remote.
    assert sys.argv[-2:] == ["--", "example"]
    assert "-NT" in sys.argv and "BatchMode=yes" in sys.argv
    local, remote = sys.argv[sys.argv.index("-L")+1].split(":")
    Path("ssh.pid").write_text(str(os.getpid()))
    with socket.socket(socket.AF_UNIX) as listener:
        listener.bind(local)
        listener.listen()
        while True:
            client, _ = listener.accept()
            with client, socket.socket(socket.AF_UNIX) as peer:
                try:
                    peer.connect(remote)
                    while True:
                        src = select.select([client, peer], [], [], 6)[0][0]
                        data = src.recv(65536)
                        if not data:
                            break
                        (peer if src == client else client).sendall(data)
                except (OSError, IndexError):
                    pass


def test(binary, peer_binary, root, *, real_ssh=False):
    def environment(home):
        return dict(HOME=str(home), XDG_RUNTIME_DIR=str(home), XDG_CONFIG_HOME=str(home/"config"),
                    XDG_STATE_HOME=str(home/"state"), TERM="xterm-256color", LANG="C.UTF-8",
                    SHELL="/bin/sh", PATH=str(root)+":"+os.environ["PATH"])

    def run(home, *args):
        return subprocess.check_output([binary if home == root else peer_binary, *args],
                                       env=environment(home), cwd=home, timeout=10)

    peer = root/"peer"
    if not real_ssh:
        script = root/"ssh"
        script.write_text("#!/bin/sh\nexec " + shlex.join([sys.executable, str(Path(__file__).resolve()),
                                                           "forward"]) + ' "$@"\n')
        script.chmod(0o700)
    fd, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 22, 96, 0, 0))
    initial = termios.tcgetattr(slave)
    proc = None

    def see(*texts, timeout=7):
        data = b""
        until = time.monotonic()+timeout
        while time.monotonic() < until:
            if select.select([fd], [], [], .1)[0]:
                data += os.read(fd, 65536)
                if all(s in data for s in texts):
                    return
            if proc.poll() is not None:
                break
        raise AssertionError(([s for s in texts if s not in data], proc.poll(), data[:1700],data[-200:]))

    try:
        for home, name in [(root, "local"), (peer, "distant")]:
            (home/"config/atty").mkdir(parents=True)
            (home/"config/atty/init.lisp").write_text("(configure :desk t :check-for-updates nil)\n")
            run(home, "agent", "spawn", "twins", "--name", name, "--", "echo "+name.upper()+"; sleep 180")
        run(peer, "agent", "spawn", "twins", "--new-window", "--name", "second", "--",
            "echo CHOSEN; sleep 180")
        remote = peer/"atty/default"
        row = json.loads(run(peer, "agent", "list", "--json"))[0]
        with socket.socket(socket.AF_UNIX) as client:
            client.settimeout(4)
            client.connect(str(remote))
            msg = f'(:visit "twins" "old-{row["generation"]}" {row["id"]} 22 96 nil)'.encode()
            client.sendall(str(len(msg)).encode()+b"\n"+msg)
            assert b":NO-SUCH-SESSION" in client.recv(2048).upper()
        with socket.socket(socket.AF_UNIX) as stalled:
            stalled.bind(str(root/"atty/stalled"))
            stalled.listen()
            endpoints = root/"config/atty/servers.sexp"
            endpoints.write_text(f'((:ssh "away" "example" "{remote}"))')
            proc = subprocess.Popen([binary, "attach", "twins"],
                                    cwd=root, env=environment(root), stdin=slave, stdout=slave, stderr=slave)
            see(b"LOCAL")
            os.write(fd, b"\x02S")
            see(b"Connect file", b"stalled", b"local")
            os.write(fd, b"f")
            see(b"stalled", b"local", b"away", b"second")
            os.write(fd, b"jjjd")
            see(b"paused")
            os.write(fd, b"d")
            see(b"Attach")
            os.write(fd, b"\r")
            see(b"CHOSEN")
            if not real_ssh:
                termios.tcsetwinsize(slave, (30, 170))
                os.kill(proc.pid, signal.SIGWINCH)
                see(b"Servers", b"away", b"local", b"twins")
                termios.tcsetwinsize(slave, (22, 96))
                os.kill(proc.pid, signal.SIGWINCH)
                see(b"CHOSEN")
            os.write(fd, b"\x02d")
            see(b"servers", b"local", b"second", b"Attach")
            os.write(fd, b"/second")
            see(b"/second", b"away")
            os.write(fd, b"\r")
            see(b"lter")  # "Fi" can be shared with the Find prompt.
            os.write(fd, b"\033")
            see(b"local", b"stalled")
            os.write(fd, b"\033[<0;6;3M\033[<0;6;3m")
            see(b"LOCAL")
            os.write(fd, b"\x02d")
            see(b"servers")
            if real_ssh:
                # Stage on a forwarded socket, drop that connection and
                # explicitly choose again after a fresh SSH authentication.
                dialog = shlex.join([sys.executable, str(Path(__file__).with_name("agents.py").resolve()), "dialog"])
                run(peer, "agent", "spawn", "ask", "--", "exec " + dialog)
                os.write(fd, b"w")
                see(b"Do you want to proceed?", b"Stage")
                os.write(fd, b"1")
                see(b"Staged on away", b"Enter Send 1")
                os.write(fd, b"d")
                see(b"Staged answer cleared")
                os.write(fd, b"w")
                see(b"paused")
                os.write(fd, b"jjd")
                see(b"Attach")
                os.write(fd, b"w")
                see(b"Do you want to proceed?", b"Stage")
                assert (peer/"answers").read_bytes() == b""
                # Last choice directly above the footer. Click Send separately.
                os.write(fd, b"\033[<0;6;21M\033[<0;6;21m")
                see(b"Enter Send 2")
                os.write(fd, b"\033[<0;6;22M\033[<0;6;22m")
                see(b"Answer sent")
                for _ in range(100):
                    if (peer/"answers").read_bytes():
                        break
                    time.sleep(.02)
                assert (peer/"answers").read_bytes() == b"2"
                print("SSH disconnect cleared the choice. Mouse review sent one answer after reconnect.")
            if binary == peer_binary and b"atty secret" in run(peer, "--help"):
                # Authorize a read through Servers. The actual value stays
                # on the peer. Only the decision crosses the forwarded socket.
                client = shlex.quote(peer_binary)
                run(peer, "agent", "spawn", "tokens", "--name", "issuer", "--",
                    f"{client} secret add dispatch -- printf 'demo-%s' value && touch issued; sleep 60")
                for _ in range(100):
                    if (peer/"issued").exists():
                        break
                    time.sleep(.05)
                assert (peer/"issued").exists()
                run(peer, "agent", "spawn", "tokens", "--name", "consumer", "--",
                    f"{client} secret request dispatch; exec /bin/sh")
                if not real_ssh:
                    os.write(fd, b"w")
                see(b"Read secret dispatch?", b"Allow once")
                # Select the new, sole waiting row after the earlier agent
                # question disappears. A changed selection cannot be staged.
                os.write(fd, b"j1")
                see(b"Staged on away", b"Enter Send 1")
                os.write(fd, b"\r")
                see(b"Answer sent")
                run(peer, "send-keys", "consumer",
                    f"{client} secret get dispatch >/dev/null && "
                    f"! {client} secret get dispatch >/dev/null && touch spent", "RET")
                for _ in range(100):
                    if (peer/"spent").exists():
                        break
                    time.sleep(.05)
                assert (peer/"spent").exists()
                print("Forwarded Review granted one read to the requesting pane")
                run(peer, "secret", "grant", "dispatch", "consumer", "pane")
                run(peer, "send-keys", "consumer", f"{client} secret get dispatch | cat", "RET")
                see(b"Masked secret dispatch", b"Revoke pane read access")
                assert b"demo-value" not in run(peer, "read-pane", "consumer")
                os.write(fd, b"j2")
                see(b"Staged on away", b"Enter Send 2")
                os.write(fd, b"\r")
                see(b"Answer sent")
                run(peer, "send-keys", "consumer",
                    f"! {client} secret get dispatch >/dev/null && touch revoked", "RET")
                for _ in range(100):
                    if (peer/"revoked").exists():
                        break
                    time.sleep(.05)
                assert (peer/"revoked").exists()
                print("Forwarded Review revoked a read after masked terminal output")
            os.write(fd, b"q")
            see(b"LOCAL")
            # The top-right Back button follows the same path as q.
            os.write(fd, b"\x02S")
            see(b"q Back to twins", b"local")
            os.write(fd, b"\033[<0;91;1M\033[<0;91;1m")
            see(b"LOCAL")
            if b"atty secret" in run(root, "--help"):
                os.write(fd, b"\x02:toggle pane privacy\r")
                see(b"Attached viewers")
                blocked = subprocess.run([binary, "read-pane", "local"], env=environment(root),
                                         cwd=root, capture_output=True, timeout=5)
                assert blocked.returncode and b"Private pane" in blocked.stdout + blocked.stderr
                os.write(fd, b" \x02:toggle pane privacy\r")
                see(b"private screen and history")
                assert b"LOCAL" not in run(root, "read-pane", "local")
                os.write(fd, b" ")
                print("Toggled private mode through Commands and cleared the live screen")
            os.write(fd, b"\x02d")
            assert proc.wait(5) == 0
        assert termios.tcgetattr(slave) == initial
        assert not list((root/"atty").glob(".links-*"))
        assert not Path("/proc", (root/"ssh.pid").read_text()).exists()
        print("Local, stalled and forwarded endpoints, guarded attach, pause, reconnect, mouse and cleanup passed")
    finally:
        if proc is not None and proc.poll() is None:
            proc.terminate()
            proc.wait(6)
        os.close(fd)
        os.close(slave)
        for home in (peer, root):
            if (home/"atty/default").is_socket():
                run(home, "stop-server")


if __name__ == "__main__":
    if sys.argv[1] == "forward":
        forward()
    else:
        with tempfile.TemporaryDirectory(prefix="atty-dir-") as home:
            test(str(Path(sys.argv[1]).resolve()), str(Path(sys.argv[-1]).resolve()), Path(home))
