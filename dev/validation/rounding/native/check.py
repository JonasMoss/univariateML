"""Native batch driver and independent binary32 cell checks with Arb fallback."""
import collections
import json
import math
import random
import struct
import subprocess
import sys
from fractions import Fraction as Q
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from profiles import NAMES, verify

FAMILIES = ("weibull", "gumbel", "frechet")
LIMIT = 0x7f800000


def f32(x):
    return struct.unpack(">f", struct.pack(">f", x))[0]


def nearest(q):
    """Binary-search exact rational cuts, including overflow and signed zero."""
    def value(i):
        if i == LIMIT:
            return Q(2**128)
        return Q(struct.unpack(">f", struct.pack(">I", i))[0])

    x = abs(q)
    lo, hi = 0, LIMIT
    while lo < hi:
        mid = (lo+hi)//2
        cut = (value(mid)+value(mid+1))/2
        if x < cut or (x == cut and mid % 2 == 0):
            hi = mid
        else:
            lo = mid+1
    return lo | ((q < 0) << 31)


def fallback(family, mu, sample):
    """Use public Arb enclosures directly, without binary64 double rounding."""
    rec = verify(sample, family, mu=mu)
    if "coefficients" not in rec:
        return rec.get("decision", rec["outcome"]), None, None
    checks = [rec["coefficients"][name] for name in NAMES[family]]
    if any("bounds" not in c for c in checks):
        return "inconclusive", None, None
    bounds = [tuple(map(Q, c["bounds"])) for c in checks]
    words = []
    for lo, hi in bounds:
        word = nearest(lo)
        if word != nearest(hi):
            return "inconclusive", None, bounds
        if word & 0x7fffffff == LIMIT:
            return "out_of_range", None, bounds
        words.append(word)
    return "certified", words, bounds


def batch(exe, samples):
    lines = [" ".join(map(str, (FAMILIES.index(f), mu, len(x), *x))) for f, mu, x in samples]
    output = subprocess.run([exe], input="\n".join(lines)+"\n", capture_output=True,
                            text=True, check=True).stdout.splitlines()
    assert len(output) == len(samples)
    for line in output:
        status, *parts = line.split()
        first, second, a, da, b, db = map(float.fromhex, parts)
        words = [struct.unpack(">I", struct.pack(">f", v))[0] for v in (first, second)]
        yield int(status), words, [(Q(a), Q(da)), (Q(b), Q(db))]


def fit32(family, sample, mu=0., exe="/tmp/profile32"):
    """Research driver. Require exact binary32 data for both native and Arb fits."""
    x = list(sample)
    if any(not math.isfinite(v) or abs(v) > (2.-2.**-23)*2.**127 or f32(v) != v
           for v in [mu, *x]):
        raise ValueError("expected finite binary32 data and threshold")
    case = family, mu, x
    status, words, _ = next(batch(exe, [case]))
    source = "native"
    outcome = ("certified", "inconclusive", "invalid_input", "unbounded")[status]
    if status == 1:
        source = "arb"
        outcome, words, _ = fallback(*case)
    if outcome != "certified":
        return dict(outcome=outcome, source=source)
    pair = tuple(struct.unpack(">f", struct.pack(">I", word))[0] for word in words)
    valid = pair[1] > 0 and (family == "gumbel" or pair[0] > 0)
    return dict(outcome=outcome, source=source, pair=pair, in_domain=valid)


def corpus():
    rng = random.Random(9401)
    for f in FAMILIES:
        mu = -.5 if f == "frechet" else 0.
        for i in range(400):
            n = (3, 10, 32, 100)[i % 4]
            if f == "gumbel":
                x = [rng.gauss(0., 1.) for _ in range(n)]
            else:
                x = [mu + math.exp(rng.gauss(0., 1.)) for _ in range(n)]
            yield "ordinary", (f, mu, list(map(f32, x)))
        tiny, top = 2.**-149, (2.-2.**-23)*2.**127
        for x in ([1., 1.+2**-23], [tiny, 2*tiny], [tiny, top], [1.]*200+[2.],
                  [1.]+[2.]*200, [top/2, top], [tiny, 1., top]):
            yield "edge", (f, 0., x)
        for i in range(60):
            x = [f32(2**rng.uniform(-149, 127)) for _ in range(8)]
            yield "edge", (f, 0., x)
    yield "edge", ("frechet", -2.**60, [1., 2.])
    yield "edge", ("frechet", -top, [1., 2.])
    yield "edge", ("frechet", -top, [top/2, top])
    yield "edge", ("frechet", 1., [1.+2**-23, 2., 3.])
    yield "edge", ("gumbel", 0., [-top, top])
    yield "edge", ("gumbel", 0., [f32(-.50534996256), f32(1.4946500374)])


def check(exe):
    groups, samples = zip(*corpus())
    count = collections.Counter()
    for group, case, result in zip(groups, samples, batch(exe, samples)):
        status, words, radii = result
        expected, reference, bounds = fallback(*case)
        try:
            if status == 0:
                assert expected == "certified" and words == reference
                for (mid, rad), (lo, hi) in zip(radii, bounds):
                    assert mid-rad <= lo <= hi <= mid+rad
            else:
                assert status == 1
                print(json.dumps(dict(family=case[0], mu=case[1], x=case[2],
                                      fallback=expected)), file=sys.stderr)
            count[group, case[0], "native" if status == 0 else expected] += 1
        except AssertionError:
            print(case, result, expected, reference, bounds, file=sys.stderr)
            raise
    bad = [("weibull", 0., []), ("weibull", 0., [0., 1.]),
           ("frechet", 1., [1., 3.]), ("gumbel", 0., [2., 2.])]
    assert [r[0] for r in batch(exe, bad)] == [2, 2, 2, 3]
    assert nearest(-Q(1, 2**150)) == 0x80000000
    assert nearest(Q(1)+Q(1, 2**24)) == 0x3f800000
    assert nearest(Q(1)+Q(3, 2**24)) == 0x3f800002
    assert nearest(Q(2**128-2**103)) == LIMIT
    assert fit32("weibull", [1., 2., 3.], exe=exe)["source"] == "native"
    assert not fit32("gumbel", [0., 2.**-149], exe=exe)["in_domain"]
    for line in Path(__file__).with_name("fallback.jsonl").read_text().splitlines():
        case = json.loads(line)
        result = fit32(case["family"], case["x"], case["mu"], exe)
        assert result["outcome"] == case["fallback"], result
    for key in sorted(count):
        print(*key, count[key])


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("assertions required")
    check(sys.argv[1] if len(sys.argv) > 1 else "/tmp/profile32")
