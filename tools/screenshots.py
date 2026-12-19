"""Capture actual Alacritty windows on a private X server, using the isolated release drill."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
from lab import lab

repo = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(repo/"tests"))
from terminals import display


def run(root, env, binary, out, samples, cloud, guide=False):
    conf = root/"alacritty.toml"
    conf.write_text('''[font]
normal = { family = "JetBrains Mono" }
size = 13
[colors.primary]
background = "#101e29"
foreground = "#e2dfe8"
[window]
padding = { x = 10, y = 9 }
dimensions = { columns = 140, lines = 30 }
''')

    def command(*argv):
        return subprocess.check_output(argv, cwd=root, env=env, timeout=10, text=True).strip()

    def capture(args, views, executable=binary):
        with subprocess.Popen(["alacritty", "--config-file", conf, "--title", "Automatty",
                               "-e", executable, *args], cwd=root, env=env) as proc:
            try:
                for _ in range(80):
                    try:
                        window = command("xdotool", "search", "--onlyvisible", "--class", "Alacritty").splitlines()[0]
                        break
                    except (subprocess.CalledProcessError, IndexError):
                        time.sleep(.1)
                else:
                    raise RuntimeError("Alacritty failed to map its window")
                command("xdotool", "windowfocus", window)
                time.sleep(.65)
                for name, keys in views:
                    if keys:
                        command("xdotool", "key", "--delay", "130", *keys)
                    time.sleep(2.1)
                    command("import", "-window", window, out/(name+".png"))
            finally:
                proc.terminate()
                proc.wait(6)

    name = "receipts" if cloud else "checkout"
    if guide:
        capture(["-L", "west", "attach", name], [("guide", ["ctrl+b", "h"]),
                 ("guide-setting", ["d", "e", "s", "k"])])
        conf.write_text(conf.read_text().replace("140, lines = 30", "60, lines = 15"))
        capture(["-L", "west", "attach", name],
                [("guide-small", ["ctrl+b", "h", "Return"])])
        return
    capture(["-L", "west", "attach", name],
            [("desk", []), ("menu", ["ctrl+b", "m"]),
             ("review", ["Escape", "ctrl+b", "shift+n", "1"])])
    capture(["-L", "west", "attach", name],
            [("inspector", ["ctrl+b", "a", "ctrl+b", "e"])])
    conf.write_text(conf.read_text().replace("140, lines = 30", "102, lines = 12"))
    capture(["servers"], [("servers", []), ("waiting", ["w"])])
    if cloud:
        conf.write_text(conf.read_text().replace("102, lines = 12", "140, lines = 30"))
        capture(["-L", "west", "attach", name],
                [("fixed", ["ctrl+b", "a", "ctrl+b", "p", "ctrl+b", "shift+n", "1", "Return", "Escape"])])
        if not (root/"fixed.json").exists():
            raise RuntimeError("Approval failed to rerun the Python app")
    if samples:
        conf.write_text(conf.read_text().replace("140, lines = 30" if cloud else "102, lines = 12", "78, lines = 20"))
        capture(["-c", '"$@" && sleep 10', "report", sys.executable, "-B",
                 str(repo/"bench/herdr.py"), "report", str(samples)], [("comparison", [])], "/bin/sh")


if __name__ == "__main__":
    guide = "--guide" in sys.argv
    if guide:
        sys.argv.remove("--guide")
    cloud = "--aws" in sys.argv
    if cloud:
        sys.argv.remove("--aws")
    if len(sys.argv) not in (3, 4):
        sys.exit("usage: screenshots.py ATTY OUTPUT_DIRECTORY [PAIRED.jsonl] [--aws] [--guide]")
    dest = Path(sys.argv[2]).resolve()
    dest.mkdir(parents=True, exist_ok=True)
    extra = {k: v for k, v in os.environ.items() if k.startswith(("GUIX_", "FONTCONFIG_"))
             or k in ("XDG_DATA_DIRS", "TERMINFO_DIRS", "LOCPATH")}
    extra.update(LIBGL_ALWAYS_SOFTWARE="1", WINIT_UNIX_BACKEND="x11")
    binary = Path(sys.argv[1]).resolve()
    with tempfile.TemporaryDirectory(prefix="atty-shots-") as home:
        with display(Path(home), "2200x1500x24") as screen:
            with lab(binary, {**extra, **screen}, cloud=cloud) as (root, env, _):
                run(root, env, binary, dest, Path(sys.argv[3]).resolve() if len(sys.argv) == 4 else None, cloud, guide)
