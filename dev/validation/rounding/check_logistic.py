"""Compare two independent enclosures and replay logistic rounding decisions."""
import argparse
import json
import math
import random
import statistics
import sys
import time
from collections import Counter
from fractions import Fraction
from pathlib import Path

from logistic import replay, verify
from verifier import bits, decode

FIXTURES = Path(__file__).with_name("logistic.jsonl")
KEYS = ("location", "scale")
TINY, TOP = math.ulp(0.), sys.float_info.max


def cases():
    rng = random.Random(95)
    for n in (3, 10, 32, 100):
        for _ in range(30):
            yield "ordinary", [rng.gauss(0., 1.) for _ in range(n)]
    yield "large", [rng.gauss(0., 1.) for _ in range(1000)]
    x, y = math.nextafter(1., 2.), math.nextafter(1., 0.)
    for sample in ([1., x], [x, math.nextafter(x, 2.)], [y, 1.],
                   [-3., 0., 3.], [-1., 0., x], [-1., TINY, 1.],
                   [-TOP, TOP], [0., TINY], [-TINY, 0.], [TINY, 3*TINY, 8*TINY],
                   [TOP/2, TOP], [1.]*1000+[2.], [1.]+[2.]*1000,
                   [0., 1., 1., x], [-TOP, -TOP/2, 0., TOP], [-1., -TINY, 1.]):
        yield "edge", sample
    for _ in range(20):
        yield "extreme", [math.ldexp(rng.uniform(-1., 1.), rng.randint(-1000, 1000))
                          for _ in range(8)]


def pair(record):
    return tuple(record["coefficients"][k]["candidate"] for k in KEYS)


def check():
    counts = Counter()
    neighbours = 0
    for group, x in cases():
        joint = verify(x)
        scalar = verify(x, method="profile")
        try:
            assert joint["decision"] == scalar["decision"] == "certified"
            assert pair(joint) == pair(scalar)
            for k in KEYS:
                if k == "location" and joint["symmetric"]:
                    continue
                a, b = (Fraction(t) for t in joint["coefficients"][k]["bounds"])
                l, r = (Fraction(t) for t in scalar["coefficients"][k]["bounds"])
                assert max(a,l) <= min(b,r)
            p = list(map(decode, pair(joint)))
            assert verify(reversed(x), candidate=p)["decision"] == "certified"
            for j, k in enumerate(KEYS):
                for direction in (-math.inf, math.inf):
                    wrong = p.copy()
                    wrong[j] = math.nextafter(p[j], direction)
                    if math.isfinite(wrong[j]):
                        rejected = verify(x, candidate=wrong)
                        assert rejected["decision"] == "excluded"
                        assert rejected["coefficients"][k]["decision"] == "excluded"
                        neighbours += 1
            counts[group, joint["precision"], joint["passes"]] += 1
        except AssertionError:
            print(json.dumps([joint, scalar]), file=sys.stderr)
            raise
    for bad in ([], [math.inf], [1., math.nan]):
        assert verify(bad)["outcome"] == "invalid_input"
    assert verify([1.,1.])["outcome"] == "unbounded"
    assert verify([0., TINY])["candidate_in_domain"] is False
    assert pair(verify([-TINY, 0.]))[0] == bits(-0.)
    assert pair(verify([-1., 0., 1.]))[0] == bits(0.)
    assert verify([-1., TINY, 1.], precisions=(96,))["decision"] == "inconclusive"
    for line in FIXTURES.read_text().splitlines():
        replay(json.loads(line))
    print(counts)
    print(sum(counts.values()), "profile matches and", neighbours, "adjacent pairs excluded")


def benchmark():
    rng = random.Random(950)
    for n in (10, 100, 1000):
        x = [rng.gauss(0., 1.) for _ in range(n)]
        expected = None
        for method in ("joint", "profile"):
            elapsed = []
            for _ in range(7):
                start = time.perf_counter_ns()
                record = verify(x, method=method)
                elapsed.append((time.perf_counter_ns()-start)/1e6)
                assert record["decision"] == "certified"
                assert expected is None or expected == pair(record)
                expected = pair(record)
            print(n, method, record["passes"], statistics.median(elapsed), "ms")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--bench", action="store_true")
    if not __debug__:
        raise RuntimeError("checks require assertions")
    if parser.parse_args().bench:
        benchmark()
    else:
        check()
