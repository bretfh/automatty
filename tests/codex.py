"""Optional live Codex TUI test. A loopback provider requests a harmless
command or file edit. We approve only a fixed printf in a disposable project.
No model key is needed."""
import http.server
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
import threading
import time


class Provider(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers.get("Content-Length", 0))))
        for item in request.get("input", []):
            if item.get("call_id") == "call_local" and item.get("type") == "function_call_output":
                self.server.output = item["output"]
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()

        def event(name, **data):
            kind = "response." + name
            payload = json.dumps(dict(type=kind, **data))
            self.wfile.write(f"event: {kind}\ndata: {payload}\n\n".encode())
            self.wfile.flush()

        event("created", response={"id": "resp_local", "model": "gpt-5.4"})
        if self.server.first and request.get("tools"):
            self.server.first = False
            command = dict(cmd="printf atty-probe", sandbox_permissions="require_escalated",
                           justification="Allow printing the test marker?")
            if self.server.case == "edit":
                command = dict(cmd="apply_patch <<'PATCH'\n*** Begin Patch\n*** Add File: note.txt\n+hello\n*** End Patch\nPATCH")
            item = dict(type="function_call", call_id="call_local", name="exec_command",
                        arguments=json.dumps(command), id="fc_local")
        else:
            item = dict(type="message", id="msg_local", role="assistant",
                        content=[dict(type="output_text", text="Test complete.")])
        event("output_item.done", item=item, output_index=0)
        event("completed", response={"id": "resp_local", "status": "completed", "output": []})


def check(binary, home, server, case):
    server.case = case
    server.output = None
    server.first = True
    port = server.server_port
    folder = home / "work"
    folder.mkdir()
    codex_home = home / ".codex"
    codex_home.mkdir()
    (codex_home / "config.toml").write_text(f'[projects."{folder}"]\ntrust_level = "trusted"\n')
    env = dict(HOME=str(home), CODEX_HOME=str(codex_home), TERM="xterm-256color",
               LANG="C.UTF-8", PATH=os.environ["PATH"], XDG_CONFIG_HOME=str(home / "config"),
               XDG_STATE_HOME=str(home / "state"), XDG_RUNTIME_DIR=str(home))
    init = home / "config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :check-for-updates nil :desk t)")
    provider = ('model_providers.offline={name="Offline",'
                f'base_url="http://127.0.0.1:{port}/v1",wire_api="responses"}}')
    args = ["codex", "-c", "check_for_update_on_startup=false", "-c", 'model_provider="offline"',
            "-c", provider, "-m", "gpt-5.4", "-a", "on-request", "-s", "read-only"]

    def run(*args, code=0):
        result = subprocess.run([binary, *args], env=env, cwd=folder,
                                capture_output=True, text=True, timeout=15)
        assert result.returncode == code, (args, result.returncode, result.stderr)
        return result.stdout

    def wait(state, chosen=None):
        end = time.monotonic() + 15
        while time.monotonic() < end:
            row, = json.loads(run("agent", "list", "--json"))
            if row["state"] == state and (not chosen or (row["asks"] or {}).get("chosen") == chosen):
                return row
            time.sleep(.1)
        raise AssertionError((state, chosen, row, run("read-pane", "probe", "32")))

    try:
        run("agent", "spawn", "test", "--name", "probe", "--", "exec " + shlex.join(args))
        assert wait("idle")["kind"] == "codex"
        run("agent", "prompt", "probe", "test")
        row = wait("blocked", 1)
        question = row["question_id"]
        marker = "Destination: " if case == "edit" else "$ printf atty-probe"
        assert question and row["asks"]["detail"][0].startswith(marker), row
        assert marker in run("agent", "observe", "probe")
        if case == "edit":
            assert "1 +hello" in row["asks"]["detail"]
            assert row["asks"]["detail"][0].endswith("/note.txt")
        run("send-keys", "probe", "Down")
        moved = wait("blocked", 2)
        assert moved["question_id"] == question
        denial, = [o for o in moved["asks"]["options"] if o["text"].startswith("No,")]
        answer = ["agent", "answer", "probe", str(denial["n"]), "--question"]
        if case != "number":
            action = "approve" if case == "printf" else "deny"
            answer = ["agent", "act", "probe", action, "--question"]
            run(*answer, code=1)
        run(*answer, "expired", code=3)
        assert wait("blocked", 2)["question_id"] == question
        run(*answer, question)
        wait("idle")
        text = run("read-pane", "probe", "32")
        if case == "printf":
            assert "atty-probe" in (server.output or "") and "Test complete." in text, (server.output, text)
        else:
            expected = "Conversation interrupted" if case == "edit" else "canceled the request"
            assert expected in text, text
            assert not (folder / "note.txt").exists()
        run(*answer, question, code=3)
        print(f"Codex {case} passed with moved selection, stale ID, guarded decision and return to idle")
    finally:
        if (home / "atty/default").is_socket():
            run("stop-server")


if __name__ == "__main__":
    with http.server.HTTPServer(("127.0.0.1", 0), Provider) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        try:
            for case in ("edit", "printf", "number", "deny"):
                with tempfile.TemporaryDirectory(prefix="atty-codex-") as home:
                    check(Path(sys.argv[1]).resolve(), Path(home), server, case)
        finally:
            server.shutdown()
