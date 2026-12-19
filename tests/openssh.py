"""Exercise Automatty's SSH client with a private OpenSSH daemon on loopback."""
from contextlib import contextmanager
import os
from pathlib import Path
import pwd
import shlex
import shutil
import socket
import subprocess
import sys
import tempfile
import time

from servers import test


@contextmanager
def tunnel(root):
    sshd = shutil.which("sshd") or "/usr/sbin/sshd"
    ssh = shutil.which("ssh")
    user = pwd.getpwuid(os.getuid()).pw_name
    if not ssh or not Path(sshd).is_file() or os.getuid() == 0:
        raise RuntimeError("Run as an ordinary user with OpenSSH client and server installed")
    for key in ["host", "client"]:
        subprocess.run(["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", root/key],
                       check=True, timeout=10)
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    # Limit forwarding to the peer socket. No login sessions, user config, agents or persistent trust changes.
    config = root/"sshd_config"
    config.write_text(f"""ListenAddress 127.0.0.1
Port {port}
HostKey {root}/host
PidFile {root}/sshd.pid
AuthorizedKeysFile {root}/client.pub
AllowUsers {user}
AuthenticationMethods publickey
PasswordAuthentication no
KbdInteractiveAuthentication no
MaxSessions 0
AllowTcpForwarding local
PermitOpen [{root}/peer/atty/default]:*
AllowStreamLocalForwarding local
LogLevel VERBOSE
""")
    (root/"known_hosts").write_text(f"[127.0.0.1]:{port} " + (root/"host.pub").read_text())
    args = [ssh, "-F", "/dev/null", "-p", str(port), "-l", user, "-i", str(root/"client"),
            "-o", "HostName=127.0.0.1", "-o", "IdentitiesOnly=yes", "-o", "StrictHostKeyChecking=yes",
            "-o", "GlobalKnownHostsFile=/dev/null", "-o", f"UserKnownHostsFile={root}/known_hosts"]
    wrapper = root/"ssh"
    wrapper.write_text('#!/bin/sh\necho $$ > ssh.pid\nexec ' + shlex.join(args) + ' "$@"\n')
    wrapper.chmod(0o700)
    log = root/"sshd.log"
    with log.open("wb") as out, subprocess.Popen([sshd, "-D", "-e", "-f", config],
                                                stdout=out, stderr=out) as proc:
        try:
            for _ in range(100):
                if proc.poll() is not None:
                    raise RuntimeError("sshd failed")
                if "Server listening" in log.read_text():
                    break
                time.sleep(.03)
            else:
                raise TimeoutError("sshd startup")
            yield
            assert log.read_text().count("Accepted publickey") >= 2
        except Exception:
            print(log.read_text()[-1400:], file=sys.stderr)
            raise
        finally:
            proc.terminate()
            proc.wait(5)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix=".atty-ssh-", dir=Path.cwd()) as directory:
        root = Path(directory)
        with tunnel(root):
            test(str(Path(sys.argv[1]).resolve()), str(Path(sys.argv[-1]).resolve()), root,
                 real_ssh=True)
        print("OpenSSH authenticated twice and forwarded the peer's Unix socket")
