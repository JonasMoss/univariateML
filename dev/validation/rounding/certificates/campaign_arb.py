"""Independent Arb controls for ordinary and stress U1 profile requests.

The solvers find their own words without a C++ proposal. Precision is the
winning Arb stage or highest held-score stage, including exact shortcuts at
the initial stage. An inconclusive search has no certified precision.
"""
import argparse
import json
import struct
import subprocess
import sys
from collections import Counter
from itertools import chain
from pathlib import Path

import campaign_held
import campaign_joint
from wire import HELD, decode_certificate, encode_request

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import held
import llogistic
import logistic
import profiles


def value(word):
    return struct.unpack(">d", word.to_bytes(8, "big"))[0]


def solve(req):
    xs = list(map(value, req.words))
    if req.family in HELD:
        family, free = req.family.split("_")
        family = {"logistic": "logis", "loglogistic": "llogis"}.get(family, family)
        center = held.CENTER[family]
        other, = set(held.PARAMS[family]) - {center}
        is_center = free == ("location" if family in held.REAL else "scale")
        fixed = {other if is_center else center: value(req.fixed)}
        if req.threshold is not None:
            fixed["mu"] = value(req.threshold)
        return held.verify(xs, family, held=fixed)
    if req.family == "logistic":
        return logistic.verify(xs)
    if req.family == "loglogistic":
        return llogistic.verify(xs)
    mu = value(req.fixed) if req.family == "frechet" else 0.
    return profiles.verify(xs, req.family, mu=mu)


def compare(stratum, req, line, raw):
    cert = decode_certificate(raw, req)
    result = solve(req)
    decision = result.get("decision", result["outcome"])
    words = match = precision = None
    if decision == "certified":
        precision = result["precision"]
        if req.family in HELD:
            words = [int(result["candidate"], 16)]
        else:
            words = [int(c["candidate"], 16) for c in result["coefficients"].values()]
        if cert.status == "ok":
            native = [cert.first] if req.family in HELD else [cert.first, cert.second]
            match = words == native
    return dict(request=line.decode("ascii").rstrip(), stratum=stratum, family=req.family,
                decision=decision, precision=precision, match=match, words=words)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--count", type=int, default=64)
    parser.add_argument("--seed", type=int, default=2901)
    args = parser.parse_args()
    if args.count < 1:
        parser.error("count must be positive")
    cases = [(s, r) for s, r in chain(campaign_joint.cases(args.count, args.seed),
                                      campaign_held.cases(args.count, args.seed))
             if s != "boundary"]
    lines = [encode_request(r) for _, r in cases]
    proc = subprocess.run([args.producer.resolve()], input=b"".join(lines),
                          stdout=subprocess.PIPE, check=True)
    records = proc.stdout.splitlines(keepends=True)
    totals = Counter()
    with args.output.open("w") as sink:
        for (s, req), line, raw in zip(cases, lines, records, strict=True):
            row = compare(s, req, line, raw)
            sink.write(json.dumps(row) + "\n")
            totals[row["decision"], row["match"]] += 1
            if row["match"] is False:
                print("Mismatch", row, raw, file=sys.stderr, flush=True)
    print(totals)
    if any(match is False for decision, match in totals):
        raise SystemExit("Arb disagreement")


if __name__ == "__main__":
    main()
