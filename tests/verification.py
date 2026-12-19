"""Verify the offline CLI reference, release checks, live restart and disk restore."""
import json
import os
import re
from pathlib import Path
import subprocess
import sys
import tempfile


def check(exe, home):
    env = dict(HOME=str(home), XDG_RUNTIME_DIR=str(home), XDG_CONFIG_HOME=str(home/"config"),
               XDG_STATE_HOME=str(home/"state"), SHELL="/bin/sh", TERM="xterm-256color",
               LANG="C.UTF-8", PATH=os.environ["PATH"], ATTY_RELEASES_URL=home.as_uri())

    def query(*args, code=0):
        result = subprocess.run([exe, *args], cwd=home, env=env, timeout=10, capture_output=True)
        assert result.returncode == code, (args, result)
        return json.loads(result.stdout)

    entries = query("help", "--json")
    assert all(e["description"] and "current" not in e for e in entries)
    names = {e["name"] for e in entries}
    assert all(set(e.get("related", [])) <= names for e in entries)
    assert query("help", "review", "--json")[0]["example"] == "atty agent list --blocked --json"
    assert query("help", "C-b h", "--json")[0]["name"] == "browse-help"
    for key, name in [("c", "new-window"), ("C", "new-session")]:
        assert [row["name"] for row in query("help", "C-b " + key, "--json")] == [name]
    assert query("help", "split-right", "--json")[0]["key"] == "C-b 3"
    assert query("help", ":restore-command", "--json")[0]["default"] == ":SHELL"
    assert query("help", "not-a-real-command", "--json", code=1) == []
    assert not (home/"atty/default").exists()
    print(len(entries), "guide topics, commands and settings", flush=True)
    latest = home/"latest"
    latest.write_text("{}")
    current = query("update", "--check", "--json", code=2)["current"]
    cases = [("v1.bad", 2, "invalid")]
    if re.fullmatch(r"v?\d+\.\d+\.\d+(-.*)?", current):
        cases.append(("v999.0.0", 1, "available"))
        if not current.lstrip("v").startswith("0.0.0"):
            cases.append(("v0.0.0", 0, "ahead"))
    else:
        cases.append(("v999.0.0", 2, "unknown"))
    for tag, code, status in cases:
        latest.write_text(json.dumps(dict(tag_name=tag)))
        row = query("update", "--check", "--json", code=code)
        assert row["latest"] == tag and row["status"] == status, row
    try:
        subprocess.run(["sh", Path(__file__).with_name("recovery.sh").resolve(), exe],
                       cwd=home, env=env, timeout=60, check=True)
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired):
        log = home/"lab/atty/recovery.log"
        if log.is_file():
            print(log.read_text(errors="replace")[-2000:], file=sys.stderr)
        raise


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-verify-", dir="/tmp") as tmp:
        check(Path(sys.argv[1]).resolve(), Path(tmp))
