"""Read one local or forwarded Automatty server. No third-party packages."""
import argparse
import json
import os
import selectors
import subprocess
import time


class Inventory:
    """One reader per server. Close on any interruption to avoid stale replies."""

    def __init__(self, server, *, binary="atty", env=None, cwd=None):
        self.command = [binary, "-L", server, "agent"]
        self.options = dict(env=env, cwd=cwd)
        self.process = None

    def __enter__(self):
        if self.process is not None:
            raise RuntimeError("already connected")
        self.process = subprocess.Popen(
            [*self.command, "list", "--stream", "--json"], **self.options,
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, bufsize=0)
        return self

    def close(self):
        p, self.process = self.process, None
        if p:
            p.stdin.close()
            p.stdout.close()
            try:
                p.wait(timeout=.5)
            except subprocess.TimeoutExpired:
                p.kill()
                p.wait()

    def __exit__(self, *exc):
        self.close()

    def read(self, timeout=5, cancel=None):
        """Return current rows. A threading.Event can cancel a pending read."""
        if self.process is None:
            raise RuntimeError("open the inventory with a with statement")
        p = self.process
        deadline = time.monotonic() + timeout
        data = bytearray()
        try:
            with selectors.DefaultSelector() as selector:
                selector.register(p.stdout, selectors.EVENT_READ)
                p.stdin.write(b"\n")
                while not data.endswith(b"\n"):
                    if cancel is not None and cancel.is_set():
                        raise InterruptedError("inventory cancelled")
                    left = deadline - time.monotonic()
                    if left <= 0:
                        raise TimeoutError("inventory timed out")
                    if selector.select(min(left, .1)):
                        part = os.read(p.stdout.fileno(), 65536)
                        if not part:
                            raise ConnectionError("inventory stream closed")
                        data.extend(part)
            return json.loads(data)
        except BaseException:
            self.close()
            raise

    def record(self, output, after=None, timeout=5):
        """Append one metadata page. Persist its cursor only after a full write."""
        command = [*self.command, "events"]
        if after is not None:
            command.extend(["--after", after])
        page = json.loads(subprocess.check_output(command, timeout=timeout, **self.options))
        output.write(json.dumps(page) + "\n")
        output.flush()
        os.fsync(output.fileno())
        return page


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("server")
    parser.add_argument("--history", help="new private JSONL file for one page of events")
    parser.add_argument("--after", help="cursor from the last saved page")
    args = parser.parse_args()
    if args.after and not args.history:
        parser.error("--after requires --history")
    with Inventory(args.server) as server:
        for row in server.read():
            print(row["address"], row["state"])
        if args.history:
            with open(args.history, "x", opener=lambda path, flags: os.open(path, flags, 0o600)) as log:
                page = server.record(log, args.after)
                print("cursor", page["cursor"], "gap", page["gap"])
