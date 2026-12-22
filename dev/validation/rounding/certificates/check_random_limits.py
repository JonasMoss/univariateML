"""Replay the 15 former deferrals and challenge the finite scale claims."""
import argparse
from collections import Counter
from dataclasses import replace
from pathlib import Path
import subprocess

from campaign import replay
from stress_random import COHORTS, check
from wire import Certificate, decode_certificate, encode_certificate, encode_request


# Zero-based indices in the two larger pinned sweeps.
CASES = {
    6001: (81,), 6002: (24, 25, 26), 6003: (29, 54, 89),
    6101: (68, 215), 6102: (36, 37, 38, 99), 6103: (142, 203),
}


def main(producer):
    claims = Counter()
    pairs, expected = [], []
    for seed, indices in CASES.items():
        module = COHORTS[seed % 100 - 1]
        rows = list(module.samples(seed, max(indices)+1))
        cases = [rows[i] for i in indices]
        requests = [encode_request(q) for _, q, _ in cases]
        p = subprocess.run([producer, "--audit-asymmetric"], input=b"".join(requests),
                           capture_output=True, check=True)
        records = check(module, cases, p.stdout, p.stderr, [None]*len(cases))
        for record, (_, q, _), req, raw in zip(records, cases, requests,
                                                p.stdout.splitlines(keepends=True), strict=True):
            if record["issues"] or record["status"] not in ("ok", "poweroverflow"):
                raise AssertionError((seed, record))
            claims[record["status"]] += 1
            pairs.append(req+raw)
            expected.append(True)
            if record["status"] == "ok":
                c = decode_certificate(raw, q)
                for bad in (replace(c, second=c.second-1), replace(c, second=c.second+1),
                            Certificate(q, "poweroverflow")):
                    pairs.append(req+encode_certificate(bad))
                    expected.append(False)
    if claims != {"ok": 3, "poweroverflow": 12}:
        raise AssertionError(claims)
    answers, _ = replay(pairs)
    for i, (actual, want) in enumerate(zip(answers, expected, strict=True)):
        if actual != want:
            raise AssertionError((pairs[i].splitlines()[0], actual, want))
    print("Lean accepted", sum(answers), "and rejected", len(answers)-sum(answers), "alterations")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    main(parser.parse_args().producer.resolve())
