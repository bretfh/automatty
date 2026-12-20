"""Drive a real GTK input context and mouse on an isolated X display."""
import os
from pathlib import Path
import re
import select
import shlex
import subprocess
import sys
import tempfile
import time
import tty

from terminals import display


def pane():
    tty.setraw(0)
    os.write(1, b"\033[?1000h\033[?1006h\033[?1004hREADY")
    with open(Path.home() / "input", "wb", buffering=0) as stream:
        while select.select([0], [], [], 12)[0]:
            data = os.read(0, 4096)
            if not data:
                break
            stream.write(data)


def check(binary, root, x11):
    env = {k: v for k, v in os.environ.items()
           if k.startswith(("GUIX_", "FONTCONFIG_")) or k in ("PATH", "XDG_DATA_DIRS", "LOCPATH")}
    env.update(HOME=str(root), TERM="xterm-256color", SHELL="/bin/sh", LANG="C.UTF-8",
               XDG_CONFIG_HOME=str(root/"config"), XDG_RUNTIME_DIR=str(root),
               XDG_STATE_HOME=str(root/"state"), GTK_IM_MODULE="simple", GDK_BACKEND="x11",
               GTK_A11Y="none", GSK_RENDERER="cairo", **x11)
    init = root/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :desk t :check-for-updates nil)\n")
    cmd = "exec " + shlex.join([sys.executable, "-B", str(Path(__file__).resolve()), "pane"])

    def xdo(*args):
        return subprocess.check_output(["xdotool", *args], env=env, timeout=6).decode().strip()

    with subprocess.Popen(["vte-2.91-gtk4", "--", binary, "run", "input", cmd],
                          cwd=root, env=env) as terminal:
        try:
            window = xdo("search", "--sync", "--onlyvisible", "--pid", str(terminal.pid)).splitlines()[0]
            xdo("windowfocus", "--sync", window)
            for _ in range(60):
                if (root/"input").exists():
                    break
                time.sleep(.1)
            time.sleep(.3)
            xdo("key", "--delay", "80", "ctrl+shift+u", "e", "9", "Return", "ctrl+Right")
            xdo("mousemove", "--window", window, "350", "180", "click", "1", "click", "4")
            time.sleep(.7)
            data = (root/"input").read_bytes()
            assert b"\033[I" in data, data
            assert "é".encode() in data and b"\033[1;5C" in data, data
            assert re.search(rb"\033\[<0;(\d+;\d+)M\033\[<0;\1m\033\[<64;\1M", data), data
            print("GTK composition, Ctrl+Right, mouse press, release and wheel passed")
        finally:
            terminal.terminate()
            if (root/"atty/default").exists():
                subprocess.run([binary, "stop-server"], cwd=root, env=env, timeout=8, check=True)


if __name__ == "__main__":
    if sys.argv[1] == "pane":
        pane()
    else:
        with tempfile.TemporaryDirectory(prefix="atty-input-") as tmp, display(Path(tmp)) as x11:
            check(Path(sys.argv[1]).resolve(), Path(tmp), x11)
