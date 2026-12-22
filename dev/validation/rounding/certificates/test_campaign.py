"""Campaign integrity checks. No Lean installation or native build required."""
import csv
import tempfile
import unittest
from collections import defaultdict
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import campaign
from wire import Request, decode_request, encode_request


class Campaign(unittest.TestCase):
    def test_prefix(self):
        def samples(n):
            groups = defaultdict(list)
            for batch in campaign.batches(n, 2901).values():
                for s, req in batch:
                    self.assertEqual(decode_request(encode_request(req)), req)
                    groups[req.family, s].append(req)
            return groups

        small, large = samples(2), samples(24)
        self.assertEqual(len(small), 87)
        for key, pair in small.items():
            self.assertEqual(pair, large[key][:2])

    def test_malformed_verdict(self):
        for bad in (b"", b"yes\n", b"accept", b"accept\nreject\n"):
            with patch("campaign.subprocess.run", return_value=SimpleNamespace(stdout=bad)):
                with self.assertRaises(ValueError):
                    campaign.replay([b"request\nrecord\n"])

    def test_accounting(self):
        # A statistical status can be proved. A native diagnostic cannot.
        req = Request("normal", (0,))
        prefix = encode_request(req)[:-1]
        raw = b"".join(prefix + b" " + x + b"\n" for x in (b"unbounded", b"invalid", b"defer"))
        producer = SimpleNamespace(stdout=raw, stderr=b"proposal\nproposal\nunresolved\n")
        with tempfile.TemporaryDirectory() as tmp:
            args = SimpleNamespace(producer="test", output=Path(tmp), probes=0)
            with patch("campaign.subprocess.run", side_effect=[
                    producer, SimpleNamespace(stdout=b"accept\nreject\n")]):
                rows, _ = campaign.run("test", [("boundary", req)] * 3, args)
            self.assertEqual([r["result"] for r in rows], ["accepted", "rejected", "unresolved"])
            self.assertIn("certificate", rows[1])
            path = Path(tmp) / "summary.csv"
            campaign.summarize(rows, path)
            with path.open() as f:
                row = next(r for r in csv.DictReader(f) if r["requests"] == "3")
            self.assertEqual([row[k] for k in ("unique", "accepted_ok", "accepted",
                                               "rejected", "unresolved")], ["1", "0", "1", "1", "1"])

    def test_diagnostic_mismatch(self):
        req = Request("weibull", (0,))
        result = SimpleNamespace(stdout=encode_request(req)[:-1] + b" defer\n", stderr=b"proposal\n")
        with patch("campaign.subprocess.run", return_value=result):
            with self.assertRaises(ValueError):
                campaign.run("test", [("boundary", req)], SimpleNamespace(producer="test"))


if __name__ == "__main__":
    unittest.main()
