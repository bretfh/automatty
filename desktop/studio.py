"""Run scoped Studio tools against an actual client and disposable server."""
import os
from pathlib import Path
import subprocess
import sys

repo = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(repo / "tools"))
import lab
import shutil
import socket
import tempfile
import time
from contextlib import contextmanager


@contextmanager
def parcels():
    """Use the guide's unmodified app and layout with private sockets and a local port."""
    with tempfile.TemporaryDirectory(prefix="atty-parcels-") as home:
        root = Path(home) / "parcels"
        shutil.copytree(repo / "examples/parcels", root,
                        ignore=shutil.ignore_patterns(".url", "app.zip", "__pycache__", ".pytest_cache"))
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            port = sock.getsockname()[1]
        env = dict(PATH=str(repo / "dist/desktop") + os.pathsep + os.environ["PATH"],
                   HOME=home, XDG_CONFIG_HOME=str(root),
                   XDG_RUNTIME_DIR=home, XDG_STATE_HOME=home + "/state", SHELL="/bin/sh",
                   TERM="xterm-256color", LANG="C.UTF-8", PARCELS_PORT=str(port),
                   ATTY_CHECK_PARCELS="1", MINISTACK=os.getenv("MINISTACK", "ministack"))
        def cli(*args):
            return subprocess.check_output([repo / "dist/desktop/atty", "-L", "parcels", *args],
                                           cwd=root, env=env, timeout=15)
        try:
            cli("start")
            for _ in range(150):
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=.2):
                        break
                except OSError:
                    time.sleep(.1)
            else:
                raise RuntimeError(cli("read-pane", "lambda").decode())
            subprocess.run(["make", "deploy"], cwd=root, env=env, timeout=25, check=True)
            yield root, env, cli
        finally:
            if (Path(home) / "atty/parcels").is_socket():
                cli("stop-server")



with (parcels() if os.getenv("ATTY_CHECK_PARCELS") else lab.lab(repo/"dist/desktop/atty")) as (root, env, cli):
    for key in ("ASDF_OUTPUT_TRANSLATIONS", "CL_SOURCE_REGISTRY", "LD_LIBRARY_PATH",
                "GUIX_ENVIRONMENT", "LGE_ROOT", "FONTCONFIG_FILE", "XDG_DATA_DIRS"):
        if key in os.environ:
            env[key] = os.environ[key]
    env.update(SDL_VIDEO_DRIVER="offscreen", SDL_AUDIO_DRIVER="dummy",
               MESA_SHADER_CACHE_DISABLE="true", LP_NUM_THREADS="3")
    subprocess.run(["sbcl", "--noinform", "--no-userinit", "--no-sysinit",
                    "--script", str(repo/"desktop/studio.lisp")],
                   cwd=root, env=env, timeout=120, check=True)
    assert not (root/"promote.choice").exists()
    assert not (root/"route.choice").exists()
