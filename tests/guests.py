"""Run two RAM-only x86-64 Guix guests and reach their PTYs via real SSH."""
from contextlib import ExitStack
import os
from pathlib import Path
import pty
import re
import select
import shlex
import shutil
import socket
import subprocess as sp
import sys
import tempfile
import termios
import time

PROFILE = Path("/run/current-system/profile")
KERNEL = Path("/run/current-system/kernel")
REMOTE = "/run/atty/default"
OUTAGE = int(os.environ.get("ATTY_TEST_OUTAGE_SECONDS", "2"))
if not 1 <= OUTAGE <= 120:
    raise ValueError("ATTY_TEST_OUTAGE_SECONDS must be between 1 and 120")


def install(tree, binary, dest):
    """Copy a Guix ELF and its resolved libraries, preserving absolute store paths."""
    def put(path, name):
        out = tree / name.lstrip("/")
        out.parent.mkdir(parents=True, exist_ok=True)
        if not out.exists():
            shutil.copyfile(path, out)
            out.chmod(0o755)

    put(binary, dest)
    with binary.open("rb") as stream:
        interpreter = re.search(rb"/gnu/store/[^\0 ]+/ld-linux-x86-64\.so\.2", stream.read(4096))
    if not interpreter:
        raise ValueError(f"Expected a Guix x86-64 executable, got {binary}")
    loader = interpreter.group().decode()
    put(loader, loader)
    # Resolve against each program’s own runpath, independent of the host desktop.
    listing = sp.check_output([loader, "--list", binary], env={}, text=True)
    for path in re.findall(r"=> (/gnu/store/\S+)", listing):
        put(path, os.path.normpath(path))


def write(path, text, mode=0o644):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    path.chmod(mode)


def driver(tree, name):
    modules = (KERNEL/"lib/modules").glob(f"*/kernel/**/{name}.ko*")
    module = next(modules, None)
    if not module:
        raise RuntimeError(f"Cannot find the {name} network driver under {KERNEL}")
    if module.suffix == ".ko":
        shutil.copyfile(module, tree/f"{name}.ko")
    elif module.suffix == ".zst":
        with (tree/f"{name}.ko").open("wb") as out:
            sp.run(["zstd", "-dc", module.resolve()], check=True, stdout=out)
    else:
        raise ValueError(f"Expected an uncompressed or zstd-compressed driver: {module}")


def ramdisk(home, name, binary):
    tree = home/name
    tree.mkdir()
    for directory in ("proc", "sys", "dev", "run/sshd", "var/empty", "tmp", "root"):
        (tree/directory).mkdir(parents=True)
    for command in ("bin/sh", "bin/mount", "bin/mkdir", "bin/insmod", "sbin/ip"):
        install(tree, PROFILE/command, "/bin/"+Path(command).name)
    install(tree, binary, "/bin/atty")
    sshd = (PROFILE/"sbin/sshd").resolve()
    install(tree, sshd, "/bin/sshd")
    for helper in (sshd.parents[1]/"libexec").glob("sshd-*"):
        install(tree, helper, str(helper))
    driver(tree, "e1000")
    if name == "east":
        driver(tree, "sch_netem")
        for command in ("bin/sleep", "sbin/tc"):
            install(tree, PROFILE/command, "/bin/"+Path(command).name)
        # Runs inside the VM only. Keep the shell and the established SSH
        # connection alive through a complete outbound packet outage.
        write(tree/"outage", f"""#!/bin/sh
set -eu
tc qdisc replace dev eth0 root netem loss 100%
echo transmission-paused
sleep {OUTAGE}
tc -s qdisc show dev eth0 > /dev/ttyS0
tc qdisc replace dev eth0 root netem delay 60ms
echo connection-resumed
""", 0o755)
    write(tree/"etc/passwd", "root:x:0:0:root:/root:/bin/sh\nsshd:x:74:74:sshd:/var/empty:/bin/sh\n")
    write(tree/"etc/group", "root:x:0:\ntty:x:5:\nsshd:x:74:\n")
    write(tree/"etc/hosts", "127.0.0.1 localhost\n")
    write(tree/"etc/ssh/sshd_config", f"""HostKey /host
AuthorizedKeysFile /root/authorized_keys
LogLevel VERBOSE
PidFile /run/sshd.pid
AuthenticationMethods publickey
PasswordAuthentication no
KbdInteractiveAuthentication no
PermitRootLogin prohibit-password
MaxSessions 0
AllowTcpForwarding local
AllowStreamLocalForwarding local
PermitOpen [{REMOTE}]:*
""")
    (tree/"root").chmod(0o700)
    shutil.copy(home/"client.pub", tree/"root/authorized_keys")
    keygen(tree/"host")
    write(tree/"root/.config/atty/init.lisp", "(configure :desk t :check-for-updates nil)\n")
    write(tree/"init", f"""#!/bin/sh
set -eu
export PATH=/bin HOME=/root XDG_RUNTIME_DIR=/run TERM=xterm-256color SHELL=/bin/sh LANG=C.UTF-8
mount -n -t devtmpfs devtmpfs /dev
mkdir -p /dev/pts
mount -n -t devpts devpts /dev/pts
mount -n -t proc proc /proc
mount -n -t sysfs sysfs /sys
insmod /e1000.ko
if [ -e /sch_netem.ko ]; then insmod /sch_netem.ko; fi
ip link set lo up
ip addr add 10.0.2.15/24 dev eth0
ip link set eth0 up
echo {name} > /proc/sys/kernel/hostname
read boot_id < /proc/sys/kernel/random/boot_id
echo boot_id=$boot_id
atty version
atty agent spawn deploy --name console-{name} -- 'echo guest-{name}; exec /bin/sh -i'
atty agent list --json
exec /bin/sshd -D -e -f /etc/ssh/sshd_config
""", 0o755)
    image = home/(name+".cpio")
    files = "\n".join(str(p.relative_to(tree)) for p in sorted(tree.rglob("*")))+"\n"
    with image.open("wb") as out:
        sp.run(["cpio", "--quiet", "--owner=0:0", "-oH", "newc"], cwd=tree,
               input=files.encode(), stdout=out, check=True)
    return image


def keygen(path):
    sp.run(["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", path], check=True)


def stop(proc):
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(8)
        except sp.TimeoutExpired:
            proc.kill()
            proc.wait()


def boot(stack, home, name, image):
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    log = home/(name+".log")
    proc = sp.Popen(["qemu-system-x86_64", "-nodefaults", "-no-reboot", "-display", "none",
                     "-m", "768M", "-accel", "kvm", "-cpu", "host", "-serial", "stdio",
                     "-kernel", KERNEL/"bzImage", "-initrd", image,
                     "-append", "console=ttyS0 quiet rdinit=/init panic=1",
                     "-netdev", f"user,id=lan,restrict=on,hostfwd=tcp:127.0.0.1:{port}-:22",
                     "-device", "e1000,netdev=lan"], stdin=sp.DEVNULL,
                    stdout=stack.enter_context(log.open("wb")), stderr=sp.STDOUT)
    stack.callback(stop, proc)
    pub = (home/name/"host.pub").read_text()
    with (home/"known_hosts").open("a") as out:
        out.write(f"[127.0.0.1]:{port} {pub}")
    with (home/"ssh_config").open("a") as out:
        out.write(f"Host {name}\n  HostName 127.0.0.1\n  Port {port}\n  User root\n")
    for _ in range(180):
        if proc.poll() is not None:
            break
        console = log.read_text(errors="replace")
        if "Server listening" in console:
            lines = console.splitlines()
            boot_id = next(line for line in lines if line.startswith("boot_id="))
            version = next(line for line in lines if line.startswith("atty "))
            assert "deploy:1.1" in lines, console[:900]
            print(name, version, "deploy:1.1")
            return proc, boot_id
        time.sleep(.1)
    raise RuntimeError(log.read_text(errors="replace")[:800])


def exercise(stack, home, client, east):
    wrapper = [shutil.which("ssh"), "-F", str(home/"ssh_config"), "-i", str(home/"client"),
               "-o", "IdentitiesOnly=yes", "-o", "StrictHostKeyChecking=yes",
               "-o", "GlobalKnownHostsFile=/dev/null", "-o", f"UserKnownHostsFile={home}/known_hosts"]
    write(home/"ssh", '#!/bin/sh\nexec '+shlex.join(wrapper)+' "$@" 2>>ssh.log\n', 0o700)
    env = dict(PATH=str(home)+":"+os.environ["PATH"], HOME=str(home), XDG_RUNTIME_DIR=str(home),
               TERM="xterm-256color", SHELL="/bin/sh", LANG="C.UTF-8")
    fd, slave = pty.openpty()
    stack.callback(os.close, fd)
    stack.callback(os.close, slave)
    termios.tcsetwinsize(slave, (24, 120))
    args = [client, "servers", "--ssh", "east", "east", REMOTE, "--ssh", "west", "west", REMOTE]
    proc = sp.Popen(args, cwd=home, env=env, stdin=slave, stdout=slave, stderr=slave)
    stack.callback(stop, proc)

    def wait_for(*markers, timeout=12, alternative=()):
        data = b""
        end = time.monotonic()+timeout
        while time.monotonic() < end and proc.poll() is None:
            if select.select([fd], [], [], .2)[0]:
                data += os.read(fd, 65536)
                if all(m in data for m in markers):
                    return True
                if alternative and all(m in data for m in alternative):
                    return False
        visible = re.sub(rb"\x1b\[[0-9;?]*[A-Za-z]", b"", data)
        raise AssertionError((markers, b" ".join(visible.split())[-1000:]))

    wait_for(b"console-east", b"console-west")
    os.write(fd, b"j\r")
    wait_for(b"guest-west")
    os.write(fd, b"export CHECK=kept; echo connected-$((21+21))\r")
    wait_for(b"connected-42")
    os.write(fd, b"\x02d")
    wait_for(b"console-east", b"console-west")
    # Choose the first endpoint and take it down while the client is attached.
    os.write(fd, b"\r")
    wait_for(b"guest-east")
    os.write(fd, b"CHECK=east; /outage\r")
    # Around OpenSSH's keepalive deadline either outcome is possible.
    # Require the original tunnel for brief loss and a new one for long loss.
    returned = wait_for(b"Lost connection to east", b"console-west", b"2 / 2 online",
                        timeout=OUTAGE + 35, alternative=(b"transmission-paused", b"connection-resumed"))
    if OUTAGE >= 35:
        assert returned, "Expected SSH to exhaust its keepalives"
    elif OUTAGE <= 12:
        assert not returned, "Short interruption ended the SSH connection"
    if returned:
        os.write(fd, b"\r")
        wait_for(b"transmission-paused", b"connection-resumed")
        assert (home/"east.log").read_text(errors="replace").count("Accepted publickey") >= 2
        print("Directory reconnected and Enter returned to east over a new SSH connection.")
    drops = re.search(r"dropped (\d+)", (home/"east.log").read_text(errors="replace"))
    assert drops and int(drops[1]) > 0, "No packet loss observed by the guest kernel"
    os.write(fd, b"echo resumed-$CHECK\r")
    wait_for(b"resumed-east")
    print(f"Shell resumed after 100% outbound loss for {OUTAGE} seconds.", drops[1], "packets dropped.")
    os.write(fd, b"\x02h")
    wait_for(b"Review a request")
    os.write(fd, b"check-for-updates")
    wait_for(b"On this server", b"Off", b"Default")
    os.write(fd, b"\x1b")
    wait_for(b"guest-east")
    print("East displayed the server's update setting over SSH")
    stop(east)
    wait_for(b"console-west")
    os.write(fd, b"j\r")
    wait_for(b"guest-west")
    os.write(fd, b'echo survived-$CHECK\r')
    wait_for(b"survived-kept")
    os.write(fd, b"\x02d")
    wait_for(b"servers")
    os.write(fd, b"q")
    assert proc.wait(7) == 0
    assert not list((home/"atty").glob(".links-*"))
    for name in ("east", "west"):
        assert "Accepted publickey" in (home/(name+".log")).read_text(errors="replace")
    print("Two guest PTYs with the same session address. West kept its live shell after east went down.")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="atty-vms-") as tmp, ExitStack() as stack:
        home = Path(tmp)
        keygen(home/"client")
        first, second = Path(sys.argv[1]).resolve(), Path(sys.argv[-1]).resolve()
        try:
            east, east_id = boot(stack, home, "east", ramdisk(home, "east", first))
            _, west_id = boot(stack, home, "west", ramdisk(home, "west", second))
            assert east_id != west_id, "Expected two independent Linux boots"
            exercise(stack, home, first, east)
        except Exception:
            for log in home.glob("*.log"):
                print(log.name, log.read_text(errors="replace")[:2400], file=sys.stderr)
            raise
