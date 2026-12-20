"""Check real packaged TUIs without credentials or an external model."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time


def check(binary, home, program):
    offline = "http://127.0.0.1:1"
    env = dict(HOME=str(home), XDG_CONFIG_HOME=str(home/"config"), XDG_STATE_HOME=str(home/"state"),
               XDG_RUNTIME_DIR=str(home), PATH=os.environ["PATH"], SHELL="/bin/sh",
               TERM="xterm-256color", LANG="C.UTF-8", HTTP_PROXY=offline, HTTPS_PROXY=offline,
               ANTHROPIC_BASE_URL=offline, ANTHROPIC_AUTH_TOKEN="offline",
               CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC="1", DISABLE_AUTOUPDATER="1")
    init = home/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :check-for-updates nil :desk t)")
    (home/".claude.json").write_text(json.dumps(dict(
        hasCompletedOnboarding=True, theme="dark", projects={str(home): dict(hasTrustDialogAccepted=True)})))

    def run(*args):
        return subprocess.check_output([binary, *args], cwd=home, env=env, text=True, timeout=15)

    daemon = subprocess.Popen([binary, "serve", "test", "exec " + program, "40", "120"],
                              env=env, cwd=home, stdin=subprocess.DEVNULL)
    try:
        started = time.monotonic()
        row = None
        kind, state, marker = (("claude-code", "idle", "❯") if program == "claude"
                               else ("qwen", "blocked", "Select Authentication Method"))
        for _ in range(300):
            time.sleep(.1)
            if not (home/"atty/default").is_socket():
                continue
            row, = json.loads(run("agent", "list", "--json"))
            if (row["kind"] == kind and row["state"] == state and row["state_source"] == "reader"
                    and marker in run("read-pane", "test:1.1", "40")):
                break
        else:
            raise AssertionError((program, row))
        assert row["asks"] is None
        elapsed = time.monotonic() - started
        # Move one row in the sign-in picker or type a draft. Never submit it.
        pane = "test:1.1"
        before = run("read-pane", pane, "40")
        key = "atty-offline-draft" if program == "claude" else "\x1b[B"
        run("send-keys", pane, key)
        for _ in range(60):
            after = run("read-pane", pane, "40")
            if ("atty-offline-draft" in after if program == "claude" else
                    marker in after and after.split(marker)[-1] != before.split(marker)[-1]):
                break
            time.sleep(.1)
        else:
            raise AssertionError((program, "input never appeared"))
        updated, = json.loads(run("agent", "list", "--json"))
        assert updated["asks"] is None and updated["kind"] == kind
        print(program, row["version"], state, "reader version verified:", row["verified"],
              "first observed after", round(elapsed, 2), "s, input passed", flush=True)
    finally:
        if (home/"atty/default").is_socket():
            run("stop-server")
        daemon.wait(timeout=8)


if __name__ == "__main__":
    for program in ("claude", "qwen"):
        with tempfile.TemporaryDirectory(prefix="atty-package-") as tmp:
            check(Path(sys.argv[1]).resolve(), Path(tmp), program)
