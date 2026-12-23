"""Cross-version checks. All servers and their files live in disposable homes."""
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
import time


def wait(predicate):
    for _ in range(200):
        if predicate():
            return
        time.sleep(.04)
    raise TimeoutError(predicate)


def trial(home, old, new, case, version="v0.1.8"):
    env = dict(PATH=os.environ["PATH"], LANG="C.UTF-8", SHELL="/bin/sh", TERM="xterm-256color",
               HOME=str(home), XDG_RUNTIME_DIR=str(home), XDG_CONFIG_HOME=str(home/"config"),
               XDG_STATE_HOME=str(home/"state"))
    config = home/"config/atty/init.lisp"
    config.parent.mkdir(parents=True)
    config.write_text("(configure :check-for-updates nil :restore-programs :typed :desk t)")

    def run(binary, *args, success=True):
        result = subprocess.run([binary, "-L", "lab", *args], env=env, cwd=home,
                                timeout=25, capture_output=True, check=success)
        return result.stdout if success else result

    assert (version + " (").encode() in run(old, "version").splitlines()[0]
    client, daemon = (old, new) if case in ("old-client", "rollback") else (new, old)
    try:
        if case in ("old-client", "old-daemon"):
            fixture = shlex.join([sys.executable, "-B", str(Path(__file__).with_name("agents.py").resolve()), "dialog"])
            run(daemon, "agent", "spawn", "ask", "--name", "mock", "--", "exec " + fixture)

            def question():
                return json.loads(run(daemon, "agent", "list", "--blocked", "--json"))

            wait(question)
            wait((home/"answers").exists)
            time.sleep(.6)  # Wait past the reader's settle delay.
            row, = question()
            assert row["question_id"] and row["asks"], row
            if case == "old-daemon":
                capture = run(client, "agent", "snapshot", ":" + str(row["id"]), "--redact", success=False)
                assert capture.returncode and b"cat cafe" not in capture.stdout, capture
            result = run(client, "agent", "act", ":" + str(row["id"]), "approve",
                         "--question", "0" * 32, success=False)
            assert result.returncode and (home/"answers").read_bytes() == b"", result
            assert (b"Upgrade the server" if case == "old-daemon" else b"changed") in result.stderr, result
        else:
            run(daemon, "agent", "spawn", "deploy", "--name", "console", "--", "/bin/sh")
            run(daemon, "send-keys", "console", "echo $$ > before; echo marker-$((6*7))", "RET")
            wait(lambda: (home/"before").exists() and b"marker-42" in run(daemon, "read-pane", "console"))
            run(daemon, "save")
            assert len(json.loads(run(client, "agent", "list", "--json"))) == 1
            if case == "disk":
                run(daemon, "stop-server")
                run(client, "start")
            else:
                run(client, "restart-server")
            assert b"marker-42" in run(client, "read-pane", "console")
            run(client, "send-keys", "console", "echo $$ > after", "RET")
            wait(lambda: (home/"after").exists() and (home/"after").stat().st_size)
            assert ((home/"before").read_bytes() == (home/"after").read_bytes()) == (case != "disk")
            if case != "rollback":
                row, = json.loads(run(new, "agent", "list", "--json"))
                assert row["origin"] == ("disk" if case == "disk" else "live-handoff"), row
        print(version, case, "passed", flush=True)
    finally:
        if (home/"atty/lab").is_socket():
            run(new, "stop-server")


if __name__ == "__main__":
    version = sys.argv[3] if len(sys.argv) > 3 else "v0.1.8"
    assert version in ("v0.1.8", "v0.1.9", "v0.2.1")
    # The named decision and snapshot protocol changed after v0.1.8.
    cases = ["upgrade", "disk", "rollback"]
    if version == "v0.1.8":
        cases += ["old-client", "old-daemon"]
    for case in cases:
        with tempfile.TemporaryDirectory(prefix="atty-upgrade-", dir="/tmp") as temp:
            trial(Path(temp), Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve(), case, version)
