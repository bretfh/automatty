"""Compare the host PTY, a real atty pane, and the host after a client frame."""
import argparse
import contextlib
import json
import os
from pathlib import Path
import pty
import re
import select
import shlex
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
import traceback
import tty

# Each adapter takes a trailing argv. Never attach to an existing server.
HOSTS = {
    "tmux": ["tmux", "-f", "/dev/null", "-L", "test", "new-session", "-d"],
    "screen": ["screen", "-c", "screenrc", "-dmS", "test"],
    "alacritty": ["alacritty", "-e"],
    "kitty": ["kitty", "--config", "NONE", "-e"],
    "vte": ["vte-2.91-gtk4", "--"],
    "wezterm": ["wezterm", "--skip-config", "start", "--always-new-process", "--"],
    "xterm": ["xterm", "-u8", "-e"],
    "urxvt": ["urxvt", "-e"],
    "st": ["st", "-e"],
    "xfce": ["xfce4-terminal", "--disable-server", "--execute"],
    "foot": ["foot"],
    "lxterminal": ["lxterminal", "--no-remote", "-e"],
    "sakura": ["sakura", "-e"],
    "terminator": ["terminator", "-u", "-x"],
    "konsole": ["konsole", "--separate", "--nofork", "-e"],
    "qterminal": ["qterminal", "-e"],
}
HEADLESS = {"tmux", "screen", "foot"}
INPUT = {"focus": b"\033[O\033[I",
         "modified_arrow": b"\033[1;5C",
         "composed_paste": "\033[200~é e\u0301 中\033[201~".encode(),
         "literal_paste": b"\033[200~a\002d\033[<0;4;2Mb\033[201~"}
CASES = {
    "osc8_text": ("\033[4;1H\033]8;;https://example.org\033\\link\033]8;;\033\\", [4, 5]),
    "absolute": ("\033[3;4H", [3, 4]),
    "relative": ("\033[4;4H\033[2A\033[3C", [2, 7]),
    "sgr": ("\033[2;1H\033[31mred\033[0m", [2, 4]),
    "wide": ("\033[3;1H中!", [3, 4]),
    "combining": ("\033[4;1He\u0301!", [4, 3]),
    "restore": ("\033[3;2H\0337\033[1;1H\0338", [3, 2]),
    "alternate": ("\033[4;3H\033[?1049h\033[1;1H\033[?1049l", [4, 3]),
    "erase": ("\033[2;5H\033[2K", [2, 5]),
    "rewrite": ("\033[4;1Hbuilding 10%\rbuilding 90%", [4, 13]),
    "tab": ("\033[3;1H\tX", [3, 10]),
    "backspace": ("\033[2;1Hab\b!", [2, 3]),
    "insert": ("\033[3;2H\033[4hXY\033[4l", [3, 4]),
    "erase_chars": ("\033[4;3H\033[3X", [4, 3]),
    "delete_chars": ("\033[2;3Habc\033[2P", [2, 6]),
    "insert_line": ("\033[3;1H\033[L", [3, 1]),
    "delete_line": ("\033[3;1H\033[M", [3, 1]),
    "reverse_index": ("\033[3;2H\033M", [2, 2]),
    "index": ("\033[2;4H\033D", [3, 4]),
    "scroll_region": ("\033[2;4r\033[4;3H\033D", [4, 3]),
    "clamp": ("\033[r\033[3;6H\033[99A\033[99D", [1, 1]),
}
SCRIPT = [sys.executable, str(Path(__file__).resolve())]


def cursor(text="", timeout=0.8):
    os.write(1, text.encode() + b"\033[6n")
    data = b""
    until = time.monotonic() + timeout
    while (remaining := until - time.monotonic()) > 0 and select.select([0], [], [], remaining)[0]:
        data += os.read(0, 256)
        match = re.search(rb"\033\[(\d+);(\d+)R", data)
        if match:
            return [int(v) for v in match.groups()]
    return None


def probe():
    # Some GUI hosts start their child before the first frame is ready.
    # Never let a late reply masquerade as the next case's result.
    results = {}
    for name, (text, _) in CASES.items():
        reply = cursor(text, timeout=3 if not results else 0.8)
        results[name] = reply
        if reply is None:
            break
    return results


def pane(root):
    tty.setraw(0)
    result = probe()
    size = termios.tcgetwinsize(0)
    (root / "pane").write_text(json.dumps(result))
    os.write(1, b"\033[?1004h\033[?2004h\033[2J\033[1;1HATTYBEG")
    # Exercise client decoding in each host session with identical input bytes.
    observed = {}
    def read_exact(expected):
        data = b""
        while len(data) < len(expected) and select.select([0], [], [], 2)[0]:
            part = os.read(0, len(expected)-len(data))
            if not part:
                break
            data += part
        return data

    for key, expected in INPUT.items():
        data = read_exact(expected)
        # VTE and foot immediately announce the current focus when 1004
        # is enabled. Preserve that report separately from the injected pair.
        if key == "focus" and data in (b"\033[I\033[O", b"\033[O\033[O"):
            (root / "initial-focus").write_text(data[:3].hex())
            data = data[3:] + read_exact(expected[3:])
        observed[key] = data.hex()
    (root / "input").write_text(json.dumps(observed))
    for _ in range(100):
        if (root / "next").exists():
            break
        time.sleep(0.05)
    os.write(1, b"\033[3;4HATTYEND")
    # Confirm that a real client resize reaches the program, in both directions.
    sizes = [size]
    for _ in range(600):
        current = termios.tcgetwinsize(0)
        if current != sizes[-1]:
            sizes.append(current)
            if len(sizes) == 2:
                (root / "shrunk").touch()
            if current == size:
                break
        time.sleep(.01)
    (root / "sizes").write_text(json.dumps(sizes))
    os.write(1, b"\033[2J\033[3;4HNEWVIEW")
    for _ in range(100):
        if (root / "done").exists():
            break
        time.sleep(0.05)


def relay(root, binary):
    # Give the actual client its own controlling tty. Forward its output to
    # the host, then ask the *host* where the last pane frame left its cursor.
    size = termios.tcgetwinsize(0)
    pid, master = pty.fork()
    if pid == 0:
        termios.tcsetwinsize(0, size)
        os.execv(binary, [binary, "run", "test", "exec " + shlex.join(SCRIPT + ["pane", str(root)])])
    frame = b""
    start = end = None
    try:
        deadline = time.monotonic() + 12
        while time.monotonic() < deadline:
            ready = select.select([master, 0], [], [], 0.12)[0]
            if end and (root / "shrunk").exists() and termios.tcgetwinsize(master) != size:
                termios.tcsetwinsize(master, size)
            if not ready:
                # The surrounding rail and bar depend on terminal dimensions.
                # Both markers are seven cells, so compare their displacement.
                if start is None and b"ATTYBEG" in frame:
                    start = cursor()
                    if not start:
                        raise TimeoutError("no host cursor report")
                    # Delimiters may span several client reads. The payload
                    # contains both a detach key and a mouse press.
                    assert b"\033[?1004h" in frame and b"\033[?2004h" in frame
                    for key, payload in INPUT.items():
                        if key == "literal_paste":
                            for part in (payload[:3], payload[3:-3], payload[-3:]):
                                os.write(master, part)
                                time.sleep(.04)
                        else:
                            os.write(master, payload)
                    (root / "next").touch()
                elif start and not end and b"ATTYEND" in frame:
                    end = cursor()
                    if not end:
                        raise TimeoutError("no cursor report before resize")
                    termios.tcsetwinsize(master, (size[0]-2, size[1]-4))
                elif end and b"NEWVIEW" in frame:
                    after = cursor()
                    return [b-a for a, b in zip(start, end)], after == end
            if master in ready:
                chunk = os.read(master, 65536)
                if not chunk:
                    break
                frame = (frame + chunk)[-65536:]
                while chunk:
                    chunk = chunk[os.write(1, chunk):]
            if 0 in ready:
                os.write(master, os.read(0, 4096))
        raise TimeoutError("client frame missing")
    finally:
        (root / "done").touch()
        os.close(master)
        os.waitpid(pid, 0)


def host(root, binary):
    saved = termios.tcgetattr(0)
    result = {"term": os.getenv("TERM"), "size": termios.tcgetwinsize(0)}
    try:
        tty.setraw(0)
        result["native"] = probe()
        result["frame"], result["cursor_restored"] = relay(root, binary)
        result["input"] = json.loads((root / "input").read_text())
        if (root / "initial-focus").exists():
            result["initial_focus"] = (root / "initial-focus").read_text()
        result["resize"] = json.loads((root / "sizes").read_text())
        result["nested"] = json.loads((root / "pane").read_text())
    except Exception:
        result["error"] = traceback.format_exc()
    finally:
        termios.tcsetattr(0, termios.TCSANOW, saved)
        (root / "out.tmp").write_text(json.dumps(result))
        (root / "out.tmp").rename(root / "out")


@contextlib.contextmanager
def display(root, screen="1280x800x24", framebuffer=False):
    # A private X server. FamilyWild and an empty display number allow
    # Xvfb to pick a free number after reading this single-use cookie.
    auth = root / "Xauthority"
    fields = [b"", b"", b"MIT-MAGIC-COOKIE-1", os.urandom(16)]
    auth.write_bytes(b"\xff\xff" + b"".join(struct.pack(">H", len(f)) + f for f in fields))
    with subprocess.Popen(["Xvfb", "-displayfd", "1", "-nolisten", "tcp", "-auth", auth,
                           "-screen", "0", screen, *(["-fbdir", str(root)] if framebuffer else [])],
                          stdout=subprocess.PIPE) as xvfb:
        try:
            if not select.select([xvfb.stdout], [], [], 10)[0]:
                raise TimeoutError("Xvfb")
            number = int(xvfb.stdout.readline())
            yield {"DISPLAY": f":{number}", "XAUTHORITY": str(auth)}
        finally:
            xvfb.terminate()


def run(name, root, binary, x11):
    root.mkdir(mode=0o700)
    adapter = HOSTS[name]
    if not shutil.which(adapter[0]):
        return {"error": f"missing {adapter[0]}"}
    config = root / "config/atty"
    config.mkdir(parents=True)
    # A responsive sidebar would change pane width at the collapse threshold.
    (config / "init.lisp").write_text("(configure :check-for-updates nil :rail-by-default nil)\n")
    env = {k: v for k, v in os.environ.items() if k.startswith(("GUIX_", "FONTCONFIG_"))
           or k in ("PATH", "XDG_DATA_DIRS", "TERMINFO_DIRS", "LOCPATH")}
    env.update(HOME=str(root), XDG_RUNTIME_DIR=str(root), XDG_STATE_HOME=str(root / "state"),
               XDG_CONFIG_HOME=str(root / "config"), LANG="C.UTF-8", SHELL="/bin/sh",
               TMUX_TMPDIR=str(root), SCREENDIR=str(root), LIBGL_ALWAYS_SOFTWARE="1", **x11)
    if name == "screen":
        (root / "screenrc").write_text("altscreen on\n")
    if name == "foot":
        env.update(WLR_BACKENDS="headless", WLR_RENDERER="pixman")
        adapter = ["cage", "--"] + adapter
    command = adapter + SCRIPT + ["host", str(root), binary]
    with open(root / "log", "wb") as log, subprocess.Popen(
            command, cwd=root, env=env, stdout=log, stderr=log, start_new_session=True) as proc:
        try:
            for _ in range(500):
                if (root / "out").exists():
                    break
                if proc.poll() not in (None, 0):
                    break
                time.sleep(0.05)
        finally:
            subprocess.run([binary, "stop-server"], cwd=root, env=env, timeout=5,
                           stdout=log, stderr=log)
            if proc.poll() is None:
                os.killpg(proc.pid, signal.SIGTERM)
                try:
                    proc.wait(timeout=3)
                except subprocess.TimeoutExpired:
                    proc.kill()
    if not (root / "out").exists():
        return {"error": "no probe report", "log": (root / "log").read_text(errors="replace")[-800:]}
    result = json.loads((root / "out").read_text())
    result["executable"] = os.path.realpath(shutil.which(HOSTS[name][0]))
    for side in ("native", "nested"):
        result[side + "_failures"] = [key for key, (_, want) in CASES.items()
                                      if result.get(side, {}).get(key) != want]
    sizes = result.get("resize", [])
    resized = (len(sizes) == 3 and sizes[0] == sizes[-1] and
               [a-b for a, b in zip(sizes[0], sizes[1])] == [2, 4])
    result["pass"] = (resized and result.get("input") == {k: v.hex() for k, v in INPUT.items()}
                      and result.get("cursor_restored") and not result.get("error")
                      and not result["native_failures"] and not result["nested_failures"]
                      and result.get("frame") == [2, 3])
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--atty", default="./atty")
    parser.add_argument("--hosts", nargs="+", choices=HOSTS, default=list(HOSTS))
    args = parser.parse_args()
    binary = str(Path(args.atty).resolve(strict=True))
    results = {}
    with tempfile.TemporaryDirectory(prefix="atm-") as temp, contextlib.ExitStack() as stack:
        root = Path(temp)
        x11 = stack.enter_context(display(root)) if set(args.hosts) - HEADLESS else {}
        for name in args.hosts:
            try:
                results[name] = run(name, root / name, binary, {} if name in HEADLESS else x11)
            except Exception:
                results[name] = {"error": traceback.format_exc()}
            print(name, "PASS" if results[name].get("pass") else "FAIL", file=sys.stderr)
    print(json.dumps(results, indent=2, ensure_ascii=False))
    passed = sum(bool(r.get("pass")) for r in results.values())
    print(f"{passed}/{len(results)} hosts passed · {2*len(CASES)+3+len(INPUT)} checks per host", file=sys.stderr)
    return int(passed != len(results))


if __name__ == "__main__":
    if sys.argv[1:2] == ["host"]:
        host(Path(sys.argv[2]), sys.argv[3])
    elif sys.argv[1:2] == ["pane"]:
        pane(Path(sys.argv[2]))
    else:
        sys.exit(main())
