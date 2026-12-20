"""Compare native Alacritty pixels with an attached pane on one private display."""
import os
from pathlib import Path
import shlex
import struct
import subprocess
import sys
import tempfile
import time

from terminals import display


def sample(path):
    # Xvfb's 24-bit XWD file has a network-order header and 32-bit pixels.
    raw = path.read_bytes()
    header, version, _, depth, width, height, _, order, _, _, _, bits, stride, *rest = struct.unpack_from(">25I", raw)
    assert (version, depth, bits) == (7, 24, 32)
    start = header + 12 * rest[6]  # ncolors
    background = (0x23475b).to_bytes(4, "little" if order == 0 else "big")
    foreground = (0xe7c92d).to_bytes(4, "little" if order == 0 else "big")
    rows = []
    for y in range(height):
        offset = start + y*stride
        row = bytearray(raw[offset:offset + width*4])
        # The high byte is padding. Mesa can fill it with 0xff.
        row[3 if order == 0 else 0::4] = bytes(width)
        # Full cells of padding at both ends make the bounds independent of
        # the glyphs, pane origin and surrounding terminal chrome.
        left, right = row.find(background*3), row.rfind(background*3)
        if left >= 0:
            rows.append(row[left:right + 12])
    if rows and any(foreground in row for row in rows):
        return rows
    return None


def capture(root, env, argv):
    with subprocess.Popen(["alacritty", "--config-file", "/dev/null", "-e", *argv],
                          cwd=root, env=env, stdout=subprocess.DEVNULL) as terminal:
        try:
            previous = None
            for _ in range(100):
                time.sleep(.1)
                if terminal.poll() is not None:
                    raise RuntimeError("Alacritty exited before drawing the sample")
                frame = sample(root/"Xvfb_screen0")
                if frame and frame == previous:
                    return frame
                previous = frame
            raise TimeoutError("no stable sample with both requested colors")
        finally:
            terminal.terminate()


def check(binary, root, x11):
    env = {k: v for k, v in os.environ.items()
           if k.startswith(("GUIX_", "FONTCONFIG_")) or k in ("PATH", "XDG_DATA_DIRS", "LOCPATH")}
    env.update(HOME=str(root), SHELL="/bin/sh", LANG="C.UTF-8", COLORTERM="truecolor",
               XDG_CONFIG_HOME=str(root/"config"), XDG_RUNTIME_DIR=str(root),
               XDG_STATE_HOME=str(root/"state"), LIBGL_ALWAYS_SOFTWARE="1", **x11)
    init = root/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :desk t :check-for-updates nil)\n")

    def command(word):
        text = "\033[48;2;35;71;91;38;2;231;201;45m    " + word + " λ ├─ █    \033[0m"
        return "printf %s " + shlex.quote(text) + "; sleep 20"

    plain = capture(root, env, ["/bin/sh", "-c", command("cafe")])
    accented = command("cafe\u0301")
    direct = capture(root, env, ["/bin/sh", "-c", accented])
    assert plain != direct, "the native font did not distinguish the accent"
    try:
        attached = capture(root, env, [binary, "run", "pixels", accented])
        assert direct == attached, (len(direct), len(attached), len(direct[0]), len(attached[0]))
        print(f"Alacritty native and Desk pixels match at {len(direct[0])//4} × {len(direct)}, including the accent")
    finally:
        if (root/"atty/default").is_socket():
            subprocess.run([binary, "stop-server"], cwd=root, env=env, timeout=8, check=True)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-pixels-") as tmp:
        with display(Path(tmp), framebuffer=True) as x11:
            check(Path(sys.argv[1]).resolve(), Path(tmp), x11)
