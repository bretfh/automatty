"""A parcel tracker served by a Lambda function URL."""
import json

PARCELS = {
    "/parcels/1042": {"id": 1042, "status": "in transit", "city": "Boston"},
    "/parcels/1043": {"id": 1043, "status": "delivered", "city": "Portland"},
}


def handler(event, context):
    parcel = PARCELS.get(event["rawPath"])
    body = parcel or {"error": "parcel not found"}
    return {
        "statusCode": 200 if parcel else 404,
        "headers": {"content-type": "application/json"},
        "body": json.dumps(body) + "\n",
    }
