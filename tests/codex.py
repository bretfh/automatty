"""Optional live Codex TUI test. A loopback provider requests a harmless
command or file edit. The approved actions print a marker or add known files in a disposable project.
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
        if self.server.case == "recover" and request.get("tools"):
            self.server.turns.append((self.headers.get("thread-id"), json.dumps(request.get("input", []))))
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
            if self.server.case.startswith("edit"):
                patch = "*** Add File: note.txt\n+hello\n"
                if self.server.case == "edit-multi":
                    patch += "*** Add File: next.txt\n+world\n"
                command = dict(cmd=f"apply_patch <<'PATCH'\n*** Begin Patch\n{patch}*** End Patch\nPATCH")
            item = dict(type="function_call", call_id="call_local", name="exec_command",
                        arguments=json.dumps(command), id="fc_local")
        else:
            item = dict(type="message", id="msg_local", role="assistant",
                        content=[dict(type="output_text", text="Test complete.")])
        event("output_item.done", item=item, output_index=0)
        event("completed", response={"id": "resp_local", "status": "completed", "output": []})


def check(binary, home, server, case, inspect_request=None):
    server.case = case
    server.output = None
    server.first = case != "recover"
    server.turns = []
    port = server.server_port
    folder = home / "work"
    folder.mkdir()
    codex_home = home / ".codex"
    codex_home.mkdir()
    (codex_home / "config.toml").write_text(f'[projects."{folder}"]\ntrust_level = "trusted"\n')
    # A background plugin catalog clone can outlive the daemon and write
    # into the disposable home while TemporaryDirectory is closing it.
    env = dict(HOME=str(home), CODEX_HOME=str(codex_home), TERM="xterm-256color",
               GIT_ALLOW_PROTOCOL="", HISTFILE=os.devnull,
               LANG="C.UTF-8", SHELL="/bin/sh", PATH=os.environ["PATH"], XDG_CONFIG_HOME=str(home / "config"),
               XDG_STATE_HOME=str(home / "state"), XDG_RUNTIME_DIR=str(home))
    init = home / "config/atty/init.lisp"
    init.parent.mkdir(parents=True)
    init.write_text("(configure :check-for-updates nil :desk t)")
    provider = ('model_providers.offline={name="Offline",'
                f'base_url="http://127.0.0.1:{port}/v1",wire_api="responses"}}')
    args = ["codex", "--disable", "plugins", "--disable", "apps",
            "-c", "check_for_update_on_startup=false", "-c", 'model_provider="offline"',
            "-c", provider, "-m", "gpt-5.4", "-a", "on-request", "-s", "read-only"]

    # A distribution can provide global MCP servers even in an empty home.
    # Keep those processes out of the fixture and its temporary cache.
    def enabled():
        output = subprocess.check_output([*args, "mcp", "list", "--json"], cwd=folder,
                                         env=env, stderr=subprocess.PIPE, timeout=10)
        return [x["name"] for x in json.loads(output) if x["enabled"]]

    for name in enabled():
        assert name.replace("-", "").replace("_", "").isalnum()
        args.extend(["-c", f"mcp_servers.{name}.enabled=false"])
    assert not enabled()

    if case == "recover":
        # Pin each pane to its own rollout, even with the same cwd and home.
        resume = shlex.join([*args, "resume", "{session}"])
        init.write_text("(configure :desk t :check-for-updates nil :resume-commands "
                        f"'((\"codex\" . {json.dumps(resume)})))")

    def run(*args, code=0):
        result = subprocess.run([binary, *args], env=env, cwd=folder,
                                capture_output=True, text=True, timeout=15)
        assert result.returncode == code, (args, result.returncode, result.stderr)
        return result.stdout

    def wait(state, chosen=None, name="probe"):
        end = time.monotonic() + 15
        while time.monotonic() < end:
            row, = (r for r in json.loads(run("agent", "list", "--json")) if r["name"] == name)
            if row["state"] == state and (not chosen or (row["asks"] or {}).get("chosen") == chosen):
                return row
            time.sleep(.1)
        raise AssertionError((state, chosen, row, run("read-pane", "probe", "80")))

    daemon = None
    try:
        if case in ("edit-multi", "recover"):
            # The default 24-row pane clips the first file's heading.
            daemon = subprocess.Popen([binary, "serve", "test", "exec " + shlex.join(args), "50", "125"],
                                      env=env, cwd=folder, stdin=subprocess.DEVNULL)
            for _ in range(100):
                if (home / "atty/default").is_socket():
                    break
                time.sleep(.05)
            run("agent", "name", "test:1.1", "probe")
        else:
            run("agent", "spawn", "test", "--name", "probe", "--", "exec " + shlex.join(args))
        assert wait("idle")["kind"] == "codex"
        if case == "recover":
            def turn(prompt, name="probe"):
                run("agent", "prompt", name, prompt)
                for _ in range(150):
                    if any(prompt in text for _, text in server.turns):
                        wait("idle", name=name)
                        return
                    time.sleep(.1)
                raise AssertionError((prompt, run("read-pane", "probe", "80"), server.turns))

            turn("before-restart-179")
            original = server.turns[-1][0]
            run("agent", "spawn", "test", "--new-window", "--name", "peer", "--", "exec " + shlex.join(args))
            wait("idle", name="peer")
            turn("other-thread-318", "peer")
            peer = server.turns[-1][0]
            assert peer and original and peer != original
            run("save")
            saved = [f.read_text() for f in (home/"state/atty/default/panes").glob("*.sexp")]
            assert all(any(id_ in pane and ":ROLLOUT" in pane for pane in saved) for id_ in (peer, original)), [
                p[p.find(":FRONT"):p.find(":FRONT")+150] for p in saved]
            # Kill only the foreground daemon created for this fixture.
            daemon.kill()
            daemon.wait(timeout=8)
            run("start")
            restored = wait("idle")
            assert restored["origin"] == "disk" and restored["restore_action"] == "resume-session", restored
            turn("after-restart-281")
            resumed, text = server.turns[-1]
            assert original and resumed == original, (original, resumed)
            assert "before-restart-179" in text and "after-restart-281" in text
            assert "other-thread-318" not in text
            wait("idle", name="peer")
            turn("peer-after-724", "peer")
            resumed, text = server.turns[-1]
            assert resumed == peer and "other-thread-318" in text and "before-restart-179" not in text
            print("Codex recovered two independent conversations in the same directory after daemon failure")
            return
        run("agent", "prompt", "probe", "test")
        row = wait("blocked", 1)
        question = row["question_id"]
        marker = "Destination: " if case.startswith("edit") else "$ printf atty-probe"
        assert question and row["asks"]["detail"][0].startswith(marker), row
        assert marker in run("agent", "observe", "probe")
        if case.startswith("edit"):
            details = row["asks"]["detail"]
            assert "1 +hello" in details, details
            if case == "edit-multi":
                assert "1 +world" in details, details
                assert {Path(line.removeprefix(marker)).name for line in details
                        if line.startswith(marker)} == {"note.txt", "next.txt"}, details
            else:
                assert details[0].endswith("/note.txt")
        if inspect_request:
            inspect_request(env, folder)
            assert wait("blocked", 1)["question_id"] == question
        run("send-keys", "probe", "Down")
        moved = wait("blocked", 2)
        assert moved["question_id"] == question
        denial, = [o for o in moved["asks"]["options"] if o["text"].startswith("No,")]
        answer = ["agent", "answer", "probe", str(denial["n"]), "--question"]
        if case != "number":
            action = "approve" if case in ("printf", "edit-accept", "edit-multi") else "deny"
            answer = ["agent", "act", "probe", action, "--question"]
            run(*answer, code=1)
        run(*answer, "expired", code=3)
        assert wait("blocked", 2)["question_id"] == question
        run(*answer, question)
        wait("idle")
        text = run("read-pane", "probe", "80")
        if case == "printf":
            assert "atty-probe" in (server.output or "") and "Test complete." in text, (server.output, text)
        elif case in ("edit-accept", "edit-multi"):
            assert (folder / "note.txt").read_text() == "hello\n", text
            if case == "edit-multi":
                assert (folder / "next.txt").read_text() == "world\n", text
            assert "Test complete." in text, (server.output, text)
        else:
            expected = "Conversation interrupted" if case == "edit" else "canceled the request"
            assert expected in text, text
            assert not (folder / "note.txt").exists()
        run(*answer, question, code=3)
        print(f"Codex {case} passed with moved selection, stale ID, guarded decision and return to idle")
    finally:
        if (home / "atty/default").is_socket():
            run("stop-server")
        if daemon:
            daemon.wait(timeout=10)


if __name__ == "__main__":
    with http.server.HTTPServer(("127.0.0.1", 0), Provider) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        try:
            for case in ("recover", "edit-accept", "edit-multi", "edit", "printf", "number", "deny"):
                with tempfile.TemporaryDirectory(prefix="atty-codex-") as home:
                    check(Path(sys.argv[1]).resolve(), Path(home), server, case)
        finally:
            server.shutdown()
