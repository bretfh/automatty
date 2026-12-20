"""Exercise installed agent TUIs inside the network-isolated Guix test container."""
import concurrent.futures
import http.server
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import threading
import time

PANE = "lab:1.1"
MARKER = "atty-loopback-marker"
REPLY = "fixture-reply"


class Provider(http.server.BaseHTTPRequestHandler):
    """Serve one tool call or text reply. Also answer background title requests."""

    def log_message(self, *args):
        pass

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        gemini = "generatecontent" in self.path.lower()
        stream = "streamgeneratecontent" in self.path.lower() or body.get("stream")
        main = stream and bool(body.get("tools"))
        tool = main and self.server.permission and not self.server.asked.is_set()
        if main:
            self.server.requested.set()
            # Keep the busy indicator visible across multiple independent polls.
            time.sleep(1.3)
        args = dict(command="touch " + MARKER, description="test review")
        name = "bash" if self.server.agent == "opencode" else "run_shell_command"
        if tool:
            self.server.asked.set()
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream" if stream else "application/json")
        self.end_headers()
        if gemini:
            part = dict(functionCall=dict(name=name, args=args)) if tool else dict(text=REPLY)
            content = dict(parts=[part], role="model")
            events = [dict(candidates=[dict(content=content, finishReason="STOP", index=0)])]
        else:
            fn = dict(name=name, arguments=json.dumps(args))
            call = dict(index=0, id="id_1", type="function", function=fn)
            message = dict(role="assistant", **(dict(tool_calls=[call]) if tool else dict(content=REPLY)))
            base = dict(id="chatcmpl-001", model="test", created=int(time.time()))
            reason = "tool_calls" if tool else "stop"
            if stream:
                events = [dict(**base, object="chat.completion.chunk",
                               choices=[dict(index=0, delta=d, finish_reason=r)])
                          for d, r in [(message, None), ({}, reason)]] + ["[DONE]"]
            else:
                events = [dict(**base, object="chat.completion",
                               choices=[dict(index=0, message=message, finish_reason=reason)])]
        for event in events:
            text = event if isinstance(event, str) else json.dumps(event)
            self.wfile.write((("data: " + text + "\n\n") if stream else text).encode())
            self.wfile.flush()


def launch(name, env, url):
    if name == "cursor":
        env["LD_LIBRARY_PATH"] = "/cxx"
        return ["/cursor-agent/versions/2026.12.15-99da7c2/cursor-agent"]
    if name == "gemini":
        env.update(GEMINI_API_KEY="offline", GOOGLE_GEMINI_BASE_URL=url)
        return [os.environ["PROBE_NODE"], "/google-gemini-cli-0.74.1/gemini-cli/bundle/gemini.js"]
    if name == "qwen":
        env.update(OPENAI_API_KEY="offline", OPENAI_BASE_URL=url + "/v1", OPENAI_MODEL="test")
        return [os.environ["PROBE_QWEN"], "--auth-type", "openai", "--model", "test"]
    provider = dict(npm="@ai-sdk/openai-compatible", name="Local", models=dict(test=dict(name="test")),
                    options=dict(baseURL=url + "/v1", apiKey="offline"))
    config = dict(permission=dict(bash="ask"), model="local/test", small_model="local/test",
                  provider=dict(local=provider))
    env.update(OPENCODE_DISABLE_MODELS_FETCH="1", OPENCODE_DISABLE_AUTOUPDATE="1",
               OPENCODE_CONFIG_CONTENT=json.dumps(config))
    return ["/opencode-linux-x64-1.19.6/bin/opencode"]


def exercise(name, provider):
    root = Path("/tmp") / (name + ("-permission" if provider.permission else "-text"))
    env = dict(PATH=os.environ["PATH"], LANG="C.UTF-8", TERM="xterm-256color", USER="demo",
               HOME=str(root), SHELL="/bin/sh", XDG_RUNTIME_DIR=str(root), HISTFILE="/dev/null",
               XDG_CONFIG_HOME=str(root/"config"), XDG_STATE_HOME=str(root/"state"))
    init = root/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :desk t :check-for-updates nil)")
    argv = launch(name, env, "http://127.0.0.1:" + str(provider.server_port))

    def run(*args):
        return subprocess.check_output(["/atty", *args], cwd=root, env=env, timeout=8, text=True)

    proc = subprocess.Popen(["/atty", "serve", "lab", "exec " + shlex.join(argv), "35", "100"],
                            cwd=root, env=env, stdin=subprocess.DEVNULL)
    start = time.monotonic()
    states = []
    handled = set()
    screen = ''
    sent = working = visible = None
    try:
        while time.monotonic() - start < 45:
            time.sleep(.12)
            assert not (root/MARKER).exists(), "unexpected execution"
            if not (root/"atty/default").exists():
                continue
            row, = json.loads(run("agent", "list", "--json"))
            screen = run("read-pane", PANE, "35")
            now = time.monotonic()
            state = row["state"]
            if not states or states[-1][0] != state:
                states.append((state, round(now-start, 3)))
            recognized = row["state_source"] == "reader"
            if name == "cursor":
                # Some builds restrict access to /proc/PID/exe after startup.
                # Recheck beyond the settling period with no version evidence.
                if "Press any key to log in" in screen and now-start > 4:
                    assert row["kind"] == "cursor-agent" and recognized and state == "blocked", row
                    assert not row["asks"]
                    break
                continue
            if not sent:
                if name == "gemini":
                    for label in ("Trust folder", "● 2. Use Gemini API Key", "Enter Gemini API Key"):
                        if label in screen and label not in handled:
                            handled.add(label)
                            run("send-keys", PANE, "RET")
                            break
                if recognized and state == "idle" and ("Ask anything" in screen or "Type your message" in screen):
                    time.sleep(.3)
                    run("send-keys", PANE, "check-fixture")
                    time.sleep(.25)
                    sent = time.monotonic()
                    run("send-keys", PANE, "RET")
                continue
            if recognized and state == "working" and not working:
                working = now
            marker = "Permission required" if name == "opencode" else "Allow execution of"
            goal = marker if provider.permission else REPLY
            if goal in screen:
                visible = visible or now
                if recognized and state == ("blocked" if provider.permission else "idle"):
                    assert working and provider.requested.is_set(), states
                    assert row["kind"] == name and row["verified"], row
                    if provider.permission:
                        assert provider.asked.is_set() and MARKER in screen and row["question_id"]
                        assert not row["asks"]
                        # The footer alone cannot authorize a command.
                        refused = subprocess.run(["/atty", "agent", "act", PANE, "approve",
                                                  "--question", row["question_id"]],
                                                 env=env, cwd=root, capture_output=True, timeout=6)
                        assert refused.returncode and not (root/MARKER).exists()
                        assert marker in run("read-pane", PANE, "35")
                    break
        else:
            raise AssertionError((root.name, states, screen[-1000:]))
        print(json.dumps(dict(case=root.name, states=states, version=row["version"],
                              submit_to_working_ms=round((working-sent)*1000) if working else None,
                              visible_to_state_ms=round((now-visible)*1000) if visible else None)), flush=True)
    finally:
        if (root/"atty/default").exists():
            run("stop-server")
        proc.wait(timeout=12)
        assert not (root/MARKER).exists()


def trial(name):
    for permission in ([False] if name == "cursor" else [False, True]):
        with http.server.ThreadingHTTPServer(("127.0.0.1", 0), Provider) as server:
            server.agent = name
            server.permission = permission
            server.asked = threading.Event()
            server.requested = threading.Event()
            threading.Thread(target=server.serve_forever, daemon=True).start()
            try:
                exercise(name, server)
            finally:
                server.shutdown()


if __name__ == "__main__":
    assert set(os.listdir("/sys/class/net")) == {"lo"}, "run with tests/agent-lab.sh"
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        list(pool.map(trial, sys.argv[1:]))
