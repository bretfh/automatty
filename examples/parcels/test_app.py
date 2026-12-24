"""Exercise the deployed API over HTTP."""
import json
from pathlib import Path
from unittest import TestCase, skipUnless
from urllib.error import HTTPError
from urllib.request import urlopen


endpoint = Path(__file__).with_name(".url")


@skipUnless(endpoint.exists(), "Run make deploy in examples/parcels first")
class Parcels(TestCase):
    @classmethod
    def setUpClass(cls):
        cls.url = endpoint.read_text().strip()

    def test_in_transit(self):
        with urlopen(self.url + "/parcels/1042", timeout=5) as response:
            self.assertEqual(json.load(response)["status"], "in transit")

    def test_missing_parcel(self):
        with self.assertRaises(HTTPError) as error:
            urlopen(self.url + "/parcels/9999", timeout=5)
        self.assertEqual(error.exception.code, 404)

    def test_private_dispatch(self):
        with self.assertRaises(HTTPError) as error:
            urlopen(self.url + "/dispatch", timeout=5)
        self.assertEqual(error.exception.code, 401)
