"""Drive local Automatty daemons from MiniStack EC2 metadata. No guest or AWS account."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
from urllib.parse import urlencode
from xml.etree import ElementTree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]/"tools"))
from receipts import local_cloud, request


def exercise(exe, root, env, port):
    def ec2(action, **params):
        body = urlencode(dict(Action=action, Version="2016-11-15", **params))
        result = request(port, "POST", "/", body, {"Host": "ec2.us-east-1.localhost",
                         "Content-Type": "application/x-www-form-urlencoded"})
        return ElementTree.fromstring(result)

    def atty(*args):
        return subprocess.check_output([exe, *args], cwd=root, env=env, timeout=15)

    def reconcile(want):
        for _ in range(60):
            records = ec2("DescribeInstances").findall(".//{*}instancesSet/{*}item")
            states = {r.findtext("{*}instanceId"): r.findtext("{*}instanceState/{*}name")
                      for r in records}
            if states == want:
                break
            time.sleep(.1)
        else:
            raise AssertionError((states, want))
        for name, state in states.items():
            up = (root/"atty"/name).is_socket()
            if up and state == "stopped":
                atty("-L", name, "stop-server")
            elif not up and state == "running":
                if b"deploy" in atty("-L", name, "list"):
                    atty("-L", name, "start")
                else:
                    atty("-L", name, "agent", "spawn", "deploy", "--name", "console", "--", "/bin/sh")
        rows = json.loads(atty("agent", "list", "--all-servers", "--json"))
        assert sorted(r["server"] for r in rows) == sorted(k for k in states if states[k] == "running")
        assert all(r["name"] == "console" and r["session"] == "deploy" for r in rows)
        return {r["server"]: r for r in rows}

    result = ec2("RunInstances", ImageId="ami-0123456789abcdef0", InstanceType="t3.micro",
                 MinCount=2, MaxCount=2)
    a, b = [x.text for x in result.findall(".//{*}instanceId")]
    try:
        before = reconcile({a: "running", b: "running"})
        ec2("StopInstances", **{"InstanceId.1": a})
        remaining = reconcile({a: "stopped", b: "running"})
        assert remaining[b]["generation"] == before[b]["generation"]
        ec2("StartInstances", **{"InstanceId.1": a})
        after = reconcile({a: "running", b: "running"})
        assert after[a]["generation"] != before[a]["generation"]
        assert after[a]["id"] == before[a]["id"]
        assert after[b]["generation"] == before[b]["generation"]
        print("Two MiniStack EC2 records. One local server restored its pane, the other stayed live.")
    finally:
        for name in (a, b):
            if (root/"atty"/name).is_socket():
                atty("-L", name, "stop-server")
        ec2("TerminateInstances", **{"InstanceId.1": a, "InstanceId.2": b})


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-ec2-") as home:
        root = Path(home)
        env = dict(PATH=os.environ["PATH"], HOME=home, XDG_CONFIG_HOME=str(root/"config"),
                   XDG_RUNTIME_DIR=home, XDG_STATE_HOME=str(root/"state"), SHELL="/bin/sh",
                   LANG="C.UTF-8", TERM="xterm-256color")
        config = root/"config/atty"
        config.mkdir(parents=True)
        (config/"init.lisp").write_text("(configure :check-for-updates nil)\n")
        with local_cloud(root, env, "ec2") as port:
            exercise(Path(sys.argv[1]).resolve(), root, env, port)
