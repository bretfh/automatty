"""A parcel tracker served by a Lambda function URL."""
import hashlib
import hmac
import json
import os

PARCELS = {
    "/parcels/1042": {"id": 1042, "status": "in transit", "city": "Boston"},
    "/parcels/1043": {"id": 1043, "status": "delivered", "city": "Portland"},
}


def handler(event, context):
    if event["rawPath"] == "/dispatch":
        expected = os.environ.get("DISPATCH_TOKEN_SHA256", "")
        headers = {k.lower(): v for k, v in (event.get("headers") or {}).items()}
        scheme, _, token = headers.get("authorization", "").partition(" ")
        digest = hashlib.sha256(token.encode()).hexdigest()
        if not (expected and scheme == "Bearer" and token and hmac.compare_digest(digest, expected)):
            return {"statusCode": 401, "body": "authorization required\n"}
        return {"statusCode": 200, "body": json.dumps({"dispatch": [1042, 1043]}) + "\n"}
    parcel = PARCELS.get(event["rawPath"])
    body = parcel or {"error": "parcel not found"}
    return {
        "statusCode": 200 if parcel else 404,
        "headers": {"content-type": "application/json"},
        "body": json.dumps(body) + "\n",
    }
