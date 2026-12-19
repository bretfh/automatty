"""Wait for a packaged client while continuing to act as its terminal."""
import errno
import os
import select
import time


def wait_for_exit(master, proc, timeout):
    # The last frame and terminal reset can fill the slave's output queue.
    # A real terminal keeps reading through detach, including on macOS.
    deadline = time.monotonic() + timeout
    tail = b""
    while proc.poll() is None:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise TimeoutError((proc.args, tail))
        if not select.select([master], [], [], remaining)[0]:
            continue
        try:
            data = os.read(master, 65536)
        except OSError as exc:
            if exc.errno != errno.EIO:
                raise
            break
        if not data:
            break
        tail = (tail + data)[-800:]
    code = proc.wait(max(0, deadline - time.monotonic()))
    if code:
        raise AssertionError((proc.args, code, tail))
