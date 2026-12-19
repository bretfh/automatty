"""Check Alacritty's clipboard on a private X server after copying in Desk."""
import base64
import os
from pathlib import Path
import pty
import re
import select
import shlex
import subprocess
import sys
import tempfile
import termios
import time

from terminals import display

TEXT = "ATTY-COPY e\u0301 中 👩\u200d💻"


def copy_frame(binary, root, env):
    master, slave = pty.openpty()
    termios.tcsetwinsize(slave, (28, 120))
    command = "printf %s " + shlex.quote(TEXT) + "; sleep 30"
    client = subprocess.Popen([binary, "run", "copy", command], cwd=root, env=env,
                              stdin=slave, stdout=slave, stderr=slave)
    os.close(slave)

    def until(pattern):
        frame = b""
        deadline = time.monotonic() + 8
        while time.monotonic() < deadline:
            if select.select([master], [], [], .1)[0]:
                frame += os.read(master, 65536)
                match = re.search(pattern, frame)
                if match:
                    return match
        raise AssertionError((pattern, frame[-300:]))

    try:
        until(b"ATTY-COPY")
        os.write(master, b"\x02[")
        until(b"reading back")
        os.write(master, b"y")
        match = until(rb"\x1b\]52;c;([A-Za-z0-9+/=]+)\x07")
        assert base64.b64decode(match[1]).decode().rstrip("\n") == TEXT
        return match[0]
    finally:
        os.close(master)
        client.wait(timeout=6)
        subprocess.run([binary, "stop-server"], cwd=root, env=env, timeout=8, check=True)


def check(binary, root, x11):
    env = {k: v for k, v in os.environ.items()
           if k.startswith(("GUIX_", "FONTCONFIG_")) or k in ("PATH", "XDG_DATA_DIRS", "LOCPATH")}
    env.update(HOME=str(root), TERM="xterm-256color", SHELL="/bin/sh", LANG="C.UTF-8",
               XDG_CONFIG_HOME=str(root/"config"), XDG_RUNTIME_DIR=str(root),
               XDG_STATE_HOME=str(root/"state"), LIBGL_ALWAYS_SOFTWARE="1", **x11)
    init = root/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :desk t :check-for-updates nil)\n")
    (root/"frame").write_bytes(copy_frame(binary, root, env))
    with subprocess.Popen(["alacritty", "-o", 'terminal.osc52="OnlyCopy"', "-e", "/bin/sh", "-c",
                           'while [ ! -f "$HOME/ready" ]; do sleep .1; done; cat "$HOME/frame"; sleep 8'],
                          cwd=root, env=env) as terminal:
        try:
            subprocess.run(["xdotool", "search", "--sync", "--onlyvisible", "--class", "Alacritty",
                            "windowfocus", "--sync"], env=env, check=True, timeout=6)
            (root/"ready").touch()
            for _ in range(60):
                clipboard = subprocess.run(["xclip", "-selection", "clipboard", "-o"],
                                           capture_output=True, env=env, timeout=2)
                if clipboard.returncode == 0:
                    assert clipboard.stdout.decode().rstrip("\n") == TEXT, clipboard.stdout
                    print("Desk copy reached Alacritty and the private X clipboard intact")
                    return
                time.sleep(.1)
            raise TimeoutError((terminal.poll(), clipboard.stderr))
        finally:
            terminal.terminate()


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-copy-") as tmp, display(Path(tmp)) as x11:
        check(Path(sys.argv[1]).resolve(), Path(tmp), x11)
