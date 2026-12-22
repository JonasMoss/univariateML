"""Replay fixed-cutoff Huber and joint Gompertz against independent references."""
import math
import sys
from collections import Counter
from dataclasses import replace
from itertools import combinations_with_replacement
from pathlib import Path

from check_bridge import pair, run, verify
from check_six import request
from wire import decode_certificate, encode_certificate, encode_request

import gompertz_witness
import huber


def cases():
    for n in range(2, 7):
        for xs in combinations_with_replacement(range(-2, 3), n):
            if xs[0] != xs[-1]:
                for cutoff in (.5, 1., 1.345, 2.):
                    yield "huber", xs, (cutoff,)
    tiny = math.ulp(0.)
    for xs in ([0., -0.], [3.], [2., -1., 10., -3.], [0., tiny], [-tiny, 0.],
               [1., math.nextafter(1., 2.)], [-sys.float_info.max, sys.float_info.max]):
        yield "huber", xs, (1.345,)
    for xs in ([1., 2.], [1., 1.01], [1., 1.001], [1., math.nextafter(1., 2.)],
               [2.**-900, 2.**-899], [2.**900, 2.**901], [1., 1.5, 2.],
               [0., 1., 1., 4.], [0., 0., 1.], [0., 0.], [1., 1.], [-1., 2.]):
        yield "gompertz", xs, ()


def reference(family, xs, holds):
    if family == "huber":
        record = huber.verify(xs, *holds)
        if record["outcome"] == "singleton":
            return tuple(int(record["coefficients"][k]["candidate"], 16) for k in ("mu", "sigma"))
        return {"interval": "multiple", "unbounded": "unbounded"}[record["outcome"]]
    record = gompertz_witness.certify(xs)
    if record["outcome"] == "singleton":
        return tuple(int(record["coefficients"][k], 16) for k in ("a", "b"))
    return "invalid" if record["outcome"] == "invalid_input" else record["outcome"]


def main(exe):
    fixtures = list(cases())
    requests = [request(f, xs, *holds) for f, xs, holds in fixtures]
    batch = b"".join(map(encode_request, requests))
    raw, _ = run([exe], batch)
    records = []
    for args, req, line in zip(fixtures, requests, raw.splitlines(keepends=True), strict=True):
        c = decode_certificate(line, req)
        actual = (c.first, c.second) if c.status == "ok" else c.status
        expected = reference(*args)
        if expected != actual or encode_certificate(c) != line:
            raise AssertionError((args, expected, actual, line))
        records.append(c)
    print(Counter((c.request.family, c.status) for c in records), flush=True)
    rows = [(str(i), pair(c), b"accept\n") for i, c in enumerate(records)]
    for family in ("huber", "gompertz"):
        c = next(c for c in records if c.request.family == family and c.status == "ok")
        for key in ("first", "second"):
            bad = replace(c, **{key: getattr(c, key) ^ 1})
            rows.append((key, pair(bad), b"reject\n"))
        if family == "huber":
            bad = replace(c, tags=(1,)*len(c.tags))
        else:
            bad = replace(c, growth=(c.growth[0], c.growth[1]+1))
        rows.append(("witness", pair(bad), b"reject\n"))
        prefix, claim = pair(c).split(b" ok ")
        fields = claim.split()
        for pos, replacement in [(2, b"0"), (3, b"unknown"), (4, b"00"), (-1, b"2049")]:
            bad_fields = fields.copy()
            bad_fields[pos] = replacement
            rows.append(("malformed", prefix + b" ok " + b" ".join(bad_fields) + b"\n", b"reject\n"))
        rows.append(("classification", pair(c).split(b" ok ")[0]+b" unbounded\n", b"reject\n"))
    verify("joint replay", rows)


if __name__ == "__main__":
    main(Path(sys.argv[1]).resolve())
