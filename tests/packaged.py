"""Check real packaged TUIs without credentials or an external model."""
import http.server
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import time


class ClaudeProvider(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        req = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        tool = any(t.get("name") == "Write" for t in req.get("tools", []))
        ask = bool(tool and not self.server.asked and "atty-offline-draft" in json.dumps(req["messages"]))
        self.send_response(200)
        if not req.get("stream"):
            self.send_header("Content-Type", "application/json")
            self.end_headers()
            self.wfile.write(b'{"input_tokens":10,"content":[{"type":"text","text":"ok"}]}')
            return
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()

        def event(name, **fields):
            data = json.dumps(dict(type=name, **fields))
            self.wfile.write(f"event: {name}\ndata: {data}\n\n".encode())
            self.wfile.flush()

        event("message_start", message=dict(type="message", id="msg_local", role="assistant",
              model=req["model"], content=[], stop_reason=None, stop_sequence=None,
              usage=dict(input_tokens=10, output_tokens=1)))
        if ask:
            self.server.asked = True
            time.sleep(.9)
            event("content_block_start", index=0,
                  content_block=dict(type="tool_use", id="toolu_local", name="Write", input={}))
            payload = json.dumps(dict(file_path=str(self.server.note), content="demo"))
            event("content_block_delta", index=0, delta=dict(type="input_json_delta", partial_json=payload))
        else:
            event("content_block_start", index=0, content_block=dict(type="text", text=""))
            event("content_block_delta", index=0, delta=dict(type="text_delta", text="Done."))
        event("content_block_stop", index=0)
        event("message_delta", delta=dict(stop_reason="tool_use" if ask else "end_turn", stop_sequence=None),
              usage=dict(output_tokens=10))
        event("message_stop")


def check(binary, home, program, server=None):
    offline = "http://127.0.0.1:1"
    env = dict(HOME=str(home), XDG_CONFIG_HOME=str(home/"config"), XDG_STATE_HOME=str(home/"state"),
               XDG_RUNTIME_DIR=str(home), PATH=os.environ["PATH"], SHELL="/bin/sh",
               TERM="xterm-256color", LANG="C.UTF-8", HTTP_PROXY=offline, HTTPS_PROXY=offline,
               ANTHROPIC_BASE_URL=offline, ANTHROPIC_AUTH_TOKEN="offline",
               CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC="1", DISABLE_AUTOUPDATER="1")
    if program == "claude":
        env.update(NO_PROXY="127.0.0.1", no_proxy="127.0.0.1",
                   ANTHROPIC_BASE_URL=f"http://127.0.0.1:{server.server_port}")
    init = home/"config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :check-for-updates nil :desk t)")
    (home/".claude.json").write_text(json.dumps(dict(
        hasCompletedOnboarding=True, theme="dark", projects={str(home): dict(hasTrustDialogAccepted=True)})))

    def run(*args):
        return subprocess.check_output([binary, *args], cwd=home, env=env, text=True, timeout=15)

    launch = "claude --permission-mode default" if program == "claude" else program
    daemon = subprocess.Popen([binary, "serve", "test", "exec " + launch, "40", "120"],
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
        # Navigate Qwen without signing in. Claude talks only to our local provider.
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
        if program == "claude":
            run("send-keys", pane, "RET")
            states = []
            for _ in range(140):
                time.sleep(.1)
                current, = json.loads(run("agent", "list", "--json"))
                if not states or current["state"] != states[-1]:
                    states.append(current["state"])
                if current["question_id"]:
                    break
            else:
                raise AssertionError((server.asked, states, run("read-pane", pane, "40")[-600:]))
            assert server.asked and "working" in states and current["state"] == "blocked", states
            assert "atty-note.txt" in current["asks"]["question"] and current["asks"]["inspect_pane"]
            assert "demo" in run("read-pane", pane, "40")
            assert not server.note.exists()
            qid = current["question_id"]
            stale = subprocess.run([binary, "agent", "act", pane, "deny", "--question", "0"*32],
                                   env=env, cwd=home, timeout=10, capture_output=True)
            assert stale.returncode == 3 and not server.note.exists()
            run("agent", "act", pane, "deny", "--question", qid)
            for _ in range(100):
                final, = json.loads(run("agent", "list", "--json"))
                if final["state"] == "idle" and not final["question_id"]:
                    break
                time.sleep(.1)
            else:
                raise AssertionError(("did not return to idle", final))
            assert not server.note.exists()
            print("Claude write denied, file absent and reader back at idle", flush=True)
    finally:
        if (home/"atty/default").is_socket():
            run("stop-server")
        daemon.wait(timeout=8)


if __name__ == "__main__":
    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), ClaudeProvider) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        with tempfile.TemporaryDirectory(prefix="atty-package-") as tmp:
            server.asked = False
            server.note = Path(tmp)/"atty-note.txt"
            try:
                check(Path(sys.argv[1]).resolve(), Path(tmp), "claude", server)
            finally:
                server.shutdown()
    with tempfile.TemporaryDirectory(prefix="atty-package-") as tmp:
        check(Path(sys.argv[1]).resolve(), Path(tmp), "qwen")
