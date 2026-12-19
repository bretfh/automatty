"""Isolated release drill, with an optional local MiniStack receipt service."""
from contextlib import contextmanager, ExitStack
import json
import os
from pathlib import Path
import random
import shutil
import subprocess
from receipts import stack
import sys
import tempfile
import time
import tty

# Use the regular server, PTYs, screen reader and input protocol. MiniStack only uses loopback.
workspace = '''(configure :desk t :theme :harbor :check-for-updates nil)
(defserver west
  (session "checkout"
    (window "release"
      (columns
        (pane "exec python3 -B lab.py checklist" :name "Preflight")
        (pane "exec python3 -B lab.py metrics" :name "Canary")))
    (window "approval" (pane "exec python3 -B lab.py promote" :name "Release bot")))
  (session "payments"
    (window "events" (pane "exec python3 -B lab.py events" :name "Event stream"))))
(defserver east
  (session "gateway"
    (window "routing" (pane "exec python3 -B lab.py route" :name "Traffic bot"))))
'''

questions = {"promote": "Expand checkout from 5% to 25%?", "route": "Shift gateway traffic to the new pool?"}
aqua, blue, amber, muted, green, bright = 86, 117, 222, 109, 121, 231


def ink(color, text):
    return f"\033[38;5;{color}m{text}\033[0m"


def page(lines):
    _, rows = os.get_terminal_size()
    print("\033[H" + "\r\n".join("\033[K" + s for s in lines[:rows-1]) + "\033[J", end="", flush=True)


def decision(key):
    return Path.home()/(key+".choice")


def receipt_view(kind):
    root = Path.home()
    for _ in range(300):
        if (root/"baseline.json").exists():
            break
        time.sleep(.05)
    else:
        raise TimeoutError("The receipt worker did not finish")
    base = json.loads((root/"baseline.json").read_text())
    while True:
        prefix = next(p for p in ("replay", "fixed", "baseline") if (root/(p+".json")).exists())
        batch = json.loads((root/(prefix+".json")).read_text())
        stable = prefix != "baseline"
        events, keys = batch["events"], batch["keys"]
        orders = len(set(events))
        held = decision("promote").exists() and decision("promote").read_bytes() == b"2"
        if kind == "events":
            lines = ["", ink(aqua, "  Orders    /    SQS deliveries"), ""]
            for name in ("baseline", "fixed", "replay"):
                path = root/(name+".json")
                if path.exists():
                    sample = json.loads(path.read_text())
                    lines.extend([ink(blue, f"  {name}   •   {len(sample['keys'])} stored objects"),
                                  *[f"  order #{n}    acknowledged" for n in sample["events"]], ""])
        elif kind == "checklist":
            lines = ["", ink(aqua, "  RECEIPTS    /    Python integration tests"), "",
                     ink(green, "  ✓  Receive orders from SQS"),
                     ink(green, "  ✓  Read back each receipt from S3"),
                     ink(green, "  ✓  Acknowledge processed messages"),
                     ink(green if stable else 210, ("  ✓" if stable else "  ✗")+"  One receipt per order"), "",
                     ink(bright, "  Retry delivery   •   order #1042"),
                     f"  Expected {orders} objects   ·   found {len(keys)}", "",
                     ink(muted, "  ─────────────────────────────────────────"), "",
                     ink(blue, "  receipts.py    /    "+("Applied fix" if stable else "Proposed fix")), "",
                     ink(210, '  − key = message["MessageId"]'),
                     ink(green, '  + key = str(order["order_id"])'), "",
                     ink(green if stable else amber,
                         f"  ✓  Verified   {len(base['keys'])} → {len(keys)} receipts" if stable else
                         ("  ●  Change held" if held else "  ▲  Waiting for your review")), "",
                     ink(muted, "  Ctrl-b S   View both servers" if stable or held else
                         "  Ctrl-b N   Review the change")]
        else:
            lines = ["", ink(aqua, "  AWS    /    MiniStack on localhost"), "",
                     ink(bright, "  SQS   orders"), "",
                     f"  {len(events)} received    {len(events)} acknowledged    {batch['queued']} queued", "",
                     ink(muted, "  ─────────────────────────────────────────"), "",
                     ink(bright, "  S3    s3://shop-receipts/"+prefix+"/"), ""]
            for key in sorted(keys):
                lines.append(ink(blue, "  └  " + key.split("/")[-1]))
            lines += ["", ink(muted, "  ─────────────────────────────────────────"), "",
                      ink(bright, "  Delivery log"), ""]
            for i, order in enumerate(events):
                repeated = order in events[:i]
                label = ("same key" if stable else "duplicate receipt") if repeated else "stored"
                lines.append(ink((green if stable else amber) if repeated else muted,
                                 f"  {i+1:02}    order #{order}    {label}"))
        page(lines)
        time.sleep(.35)


def worker(kind):
    os.chdir(Path.home())
    print("\033[?25l\033[2J", end="")
    cloud = (Path.home()/"queue.json").exists()
    if cloud:
        questions.update(promote="Use the order ID as the S3 object key?",
                         route="Replay the batch after the fix passes?")
        if kind in ("checklist", "metrics", "events"):
            return receipt_view(kind)
    if kind in questions:
        tty.setraw(0)
        print("\033]0;✳ Claude Code\007", end="")
        page(["", ink(blue, "  LOCAL DRILL    /    Simulated approval"),
              "", "  ─────────────────────────────────────────", "",
              "  " + questions[kind], "", "  Do you want to proceed?", "",
              "  ❯ 1. Yes", "    2. No", "", "  Choose 1 or 2"])
        while (answer := os.read(0, 1)) not in (b"1", b"2"):
            if not answer:
                return
        tmp = decision(kind).with_suffix(".tmp")
        tmp.write_bytes(answer)
        tmp.rename(decision(kind))
        page(["", ink(aqua, "  Decision recorded"), "", "  "+questions[kind],
              "  " + ("Approved" if answer == b"1" else "Held"), "",
              "  Ctrl-b d   Return to the server directory"])
        subprocess.run([str(Path.home()/"atty-cli"), "agent", "signal", "idle"],
                       check=True, capture_output=True, timeout=10)
        time.sleep(3600)
        return
    rng = random.Random(214)
    tick = 0
    while True:
        state = decision("promote").read_text() if decision("promote").exists() else ""
        percent = 25 if state == "1" else 5
        if kind == "checklist":
            lines = ["", ink(aqua, "  RELEASE DRILL    /    01"), "",
                     ink(bright, "  Checkout   v2.14.0"), "  "+ink(muted, "west   ·   simulated rollout"), "",
                     ink(green, "  ✓  Build signed"), ink(green, "  ✓  Contract tests passed"),
                     ink(green, "  ✓  Database migration verified"), ink(green, "  ✓  Canary healthy"), "",
                     ink(amber if not state else aqua,
                         "  " + {"": "▲  Approval required", "1": "✓  Rollout expanded", "2": "●  Rollout held"}[state]),
                     "  "+questions["promote"], "", ink(muted, "  ─────────────────────────────────────"), "",
                     ink(blue, "  1   Ctrl-b N     Review the request"),
                     "  2   1 or 2       Choose Yes or No", "  3   Enter        Confirm the answer", "",
                     ink(muted, "  Ctrl-b S   Open both servers"),
                     ink(muted, "  Ctrl-b d   Leave the drill")]
        elif kind == "metrics":
            sample = [rng.randint(1, 7) for _ in range(36)]
            lines = ["", ink(aqua, "  SIMULATED TRAFFIC    /    WEST"), "",
                     ink(bright, f"  {percent}% of requests on v2.14.0"), "",
                     "  "+ink(blue, "━"*(percent*36//100))+ink(240, "━"*(36-percent*36//100)),
                     "", "  "+ink(muted, "Request rate")+f"          {1180+sum(sample):,} req/s",
                     "  "+ink(muted, "Latency  p95")+f"          {70+sample[-1]} ms",
                     "  "+ink(muted, "Errors      ")+ink(green, "          0.02%"), "",
                     "  "+ink(aqua, "".join("▁▂▃▄▅▆▇█"[v] for v in sample)), "",
                     ink(muted, "  ─────────────────────────────────────"), "",
                     ink(blue, "  Latest events"), "",
                     "  14:01   Image pinned to v2.14.0", "  14:03   Seed traffic enabled",
                     "  14:05   Checks complete",
                     ink(amber if not state else green, "  14:06   " +
                         {"": "Waiting for review", "1": "Promotion accepted", "2": "Promotion held"}[state])]
        else:
            lines = [ink(blue, "  Simulated payments    /    Events"), ""] + [
                f"  #{n:06}   payment.authorized    {ink(green, 'accepted')}" for n in range(tick, tick+14)]
        page(lines)
        tick += 1
        time.sleep(1)


@contextmanager
def lab(binary, extra=None, cloud=False):
    binary = str(Path(binary).resolve())
    with tempfile.TemporaryDirectory(prefix="atty-lab-") as directory, ExitStack() as resources:
        root = Path(directory)
        config = root/"config/atty"
        config.mkdir(parents=True)
        (root/"atty").mkdir()
        (root/"atty-cli").symlink_to(binary)
        spec = workspace
        if cloud:
            spec = (spec.replace("checkout", "receipts").replace('"release"', '"integration"')
                    .replace("Preflight", "Tests").replace("Canary", "Queue worker")
                    .replace("Release bot", "Patch review").replace("Traffic bot", "Replay job")
                    .replace("gateway", "staging").replace("routing", "replay")
                    .replace("payments", "orders"))
        (config/"init.lisp").write_text(spec)
        shutil.copyfile(Path(__file__).with_name("receipts.py"), root/"receipts.py")
        shutil.copyfile(__file__, root/"lab.py")
        env = dict(PATH=os.environ["PATH"], TERM="xterm-256color", LANG="C.UTF-8", SHELL="/bin/sh",
                   HOME=directory, XDG_CONFIG_HOME=str(root/"config"), XDG_STATE_HOME=str(root/"state"),
                   XDG_RUNTIME_DIR=directory)
        env.update(extra or {})
        if cloud:
            resources.enter_context(stack(root, env))
            worker_proc = subprocess.Popen([sys.executable, "-B", "receipts.py"],
                                           cwd=root, env=env, stdin=subprocess.DEVNULL)
            def stop_worker():
                if worker_proc.poll() is None:
                    worker_proc.terminate()
                worker_proc.wait(5)
            resources.callback(stop_worker)
            for _ in range(200):
                if (root/"baseline.json").exists():
                    break
                if worker_proc.poll() is not None:
                    raise RuntimeError("The receipt worker failed")
                time.sleep(.1)
            else:
                raise TimeoutError("No baseline from receipt worker")

        def cli(*args):
            return subprocess.check_output([binary, *args], env=env, cwd=root, timeout=15)

        try:
            for name in ("west", "east"):
                cli("-L", name, "start")
            for _ in range(50):
                rows = json.loads(cli("agent", "list", "--all-servers", "--blocked", "--json"))
                if len(rows) == 2 and all(r.get("question_id") for r in rows):
                    break
                time.sleep(.1)
            else:
                raise RuntimeError(("Expected two readable drill prompts", rows,
                                    cli("-L", "west", "read-pane", "receipts:2.1" if cloud else "checkout:2.1")))
            yield root, env, cli
        finally:
            for name in ("west", "east"):
                if (root/"atty"/name).is_socket():
                    subprocess.run([binary, "-L", name, "stop-server"], env=env, cwd=root,
                                   stdout=subprocess.DEVNULL, timeout=10)


if __name__ == "__main__":
    if sys.argv[1:2] in (["demo"], ["aws"]):
        binary = str(Path(sys.argv[2]).resolve())
        cloud = sys.argv[1] == "aws"
        with lab(binary, cloud=cloud) as (root, env, cli):
            subprocess.run([binary, "-L", "west", "attach", "receipts" if cloud else "checkout"], env=env, cwd=root, check=True)
    else:
        worker(sys.argv[1])
