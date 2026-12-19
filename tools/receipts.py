"""Small Python receipt worker for the MiniStack rehearsal. Loopback only."""
from contextlib import contextmanager
from http.client import HTTPConnection
import json
import os
from pathlib import Path
import socket
import subprocess
import sys
import time
import xml.etree.ElementTree as ET


def request(port, method, path, data=None, headers=None):
    client = HTTPConnection("127.0.0.1", port, timeout=4)
    try:
        client.request(method, path, body=data, headers=headers or {})
        response = client.getresponse()
        body = response.read()
        if not 200 <= response.status < 300:
            raise RuntimeError((method, path, response.status, body[:240]))
        return body
    finally:
        client.close()


def sqs(port, action, **fields):
    body = request(port, "POST", "/", json.dumps(fields), {
        "X-Amz-Target": "AmazonSQS."+action, "Content-Type": "application/x-amz-json-1.0"})
    return json.loads(body or b"{}")


@contextmanager
def local_cloud(root, env, services):
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    child = dict(env, BIND_HOST="127.0.0.1", MINISTACK_HOST="127.0.0.1",
                 STATE_DIR=str(root/"cloud"), PERSIST_STATE="0", SERVICES=services,
                 DOCKER_HOST="unix://"+str(root/"no-docker.sock"), GATEWAY_PORT=str(port))
    with open(root/"stack.log", "wb") as log:
        proc = subprocess.Popen([os.getenv("MINISTACK", "ministack")], cwd=root, env=child,
                                stdin=subprocess.DEVNULL, stdout=log, stderr=log)
        try:
            for _ in range(150):
                if proc.poll() is not None:
                    raise RuntimeError((root/"stack.log").read_text()[-1200:])
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=1):
                        pass
                    break
                except OSError:
                    time.sleep(.1)
            else:
                raise TimeoutError("MiniStack did not start")
            yield port
        finally:
            if proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(8)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait()


@contextmanager
def stack(root, env):
    with local_cloud(root, env, "sqs,s3") as port:
        url = sqs(port, "CreateQueue", QueueName="orders")["QueueUrl"]
        request(port, "PUT", "/shop-receipts")
        (root/"queue.json").write_text(json.dumps([port, url]))
        yield


def run_batch(port, url, prefix, stable):
    """Retry order 1042. The original uses delivery IDs. The fix keys by order."""
    events = []
    orders = [1041, 1042, 1043, 1042]
    for order in orders:
        payload = json.dumps({"order_id": order, "currency": "USD", "total_cents": order*2})
        sqs(port, "SendMessage", QueueUrl=url, MessageBody=payload)
    for _ in orders:
        message = sqs(port, "ReceiveMessage", QueueUrl=url, MaxNumberOfMessages=1,
                      WaitTimeSeconds=2)["Messages"][0]
        order = json.loads(message["Body"])
        key = str(order["order_id"]) if stable else message["MessageId"]
        path = "/shop-receipts/"+prefix+"/"+key+".json"
        request(port, "PUT", path, message["Body"], {"Content-Type": "application/json"})
        if json.loads(request(port, "GET", path)) != order:
            raise ValueError("Stored receipt differs from order")
        sqs(port, "DeleteMessage", QueueUrl=url, ReceiptHandle=message["ReceiptHandle"])
        events.append(order["order_id"])
    listing = ET.fromstring(request(port, "GET", "/shop-receipts?list-type=2&prefix="+prefix+"/"))
    keys = [node.text for node in listing.findall(".//{*}Key")]
    remaining = sqs(port, "GetQueueAttributes", QueueUrl=url,
                    AttributeNames=["ApproximateNumberOfMessages"])["Attributes"]
    result = dict(events=events, keys=keys, queued=int(remaining["ApproximateNumberOfMessages"]))
    if sorted(events) != sorted(orders) or result["queued"] or len(keys) != (3 if stable else 4):
        raise ValueError(result)
    return result


def pipeline():
    root = Path.home()
    port, url = json.loads((root/"queue.json").read_text())

    def save(name, stable):
        result = run_batch(port, url, name, stable)
        tmp = root/(name+".tmp")
        tmp.write_text(json.dumps(result))
        tmp.rename(root/(name+".json"))

    save("baseline", False)
    while not (root/"promote.choice").exists():
        time.sleep(.1)
    if (root/"promote.choice").read_bytes() == b"1":
        save("fixed", True)
        while not (root/"route.choice").exists():
            time.sleep(.1)
        if (root/"route.choice").read_bytes() == b"1":
            save("replay", True)


if __name__ == "__main__":
    if sys.argv[1:2] == ["test"]:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="receipts-") as name:
            root = Path(name)
            with stack(root, {"HOME": name, "PATH": os.environ["PATH"]}):
                settings = json.loads((root/"queue.json").read_text())
                for stable in (False, True):
                    print(run_batch(*settings, "fixed" if stable else "baseline", stable))
    else:
        pipeline()
