"""Run from this directory with the optional research dependencies installed."""
import argparse
import json
import math
import random
import statistics
import sys
import time
from pathlib import Path

from profiles import NAMES, bits, decode, replay_profile, verify

ORACLE = Path(__file__).resolve().parents[2]/"research/evaluations/2026-12-21-weibull-rounding"
sys.path.insert(0, str(ORACLE))
from check import reference
from rounded import fit

FIXTURES = Path(__file__).with_name("profiles.jsonl")
TINY, MAX = math.ulp(0.), sys.float_info.max
CANCEL = [-0.5943855662495896, 0.4056144337504104, 1.4056144337504104]


def values(record):
    return tuple(decode(record["coefficients"][k]["candidate"]) for k in NAMES[record["family"]])


def corpus():
    rng = random.Random(94)
    for family in NAMES:
        for x in ([1., 2., 3.], [1., math.nextafter(1., 2.)],
                  [1.]*64+[2.], [1.]+[2.]*64, [TINY, 2*TINY], [TINY, MAX]):
            yield family, x, 0.
        for _ in range(40):
            mu = -0.125 if family == "frechet" else 0.
            yield family, [2**rng.uniform(-40, 40) for _ in range(rng.randint(2, 25))], mu
    yield "gumbel", [-MAX, MAX], 0.
    yield "gumbel", CANCEL, 0.
    yield "frechet", [1., 2.], -2.**60
    yield "frechet", [1., math.nextafter(1., 2.), 3.], math.nextafter(1., 0.)


def check():
    rng = random.Random(940)
    count = neighbours = joint = single = 0
    for family, x, mu in corpus():
        record = verify(x, family, mu=mu)
        try:
            assert record["decision"] == "certified"
            single += record["passes"] == 1
            z = values(record)
            assert tuple(map(bits, z)) == tuple(map(bits, fit(x, family, mu=mu)))
            if min(map(abs, z)) >= sys.float_info.min:
                assert tuple(map(bits, z)) == tuple(map(bits, reference(x, family, mu, z)))
                joint += 1
            permuted = rng.sample(x, len(x))
            assert verify(permuted, family, mu=mu, candidate=z)["decision"] == "certified"
            for j, name in enumerate(NAMES[family]):
                for direction in (-math.inf, math.inf):
                    candidate = list(z)
                    candidate[j] = math.nextafter(z[j], direction)
                    if not math.isfinite(candidate[j]):
                        continue
                    wrong = verify(x, family, mu=mu, candidate=candidate)
                    assert wrong["decision"] == "excluded", wrong
                    assert wrong["coefficients"][name]["decision"] == "excluded", wrong
                    neighbours += 1
            count += 1
        except Exception:
            print(json.dumps(record, sort_keys=True), file=sys.stderr)
            raise
    # The subtraction would collapse two distinct observations in binary64.
    assert 1. + 2.**60 == 2. + 2.**60
    assert values(verify([-3., -2., -1.], "frechet", mu=-4.)) == values(
        verify([1., 2., 3.], "invweibull"))
    for family in NAMES:
        for sample in ([], [1., math.nan], [math.inf]):
            assert verify(sample, family)["outcome"] == "invalid_input"
        assert verify([1., 1.], family)["outcome"] == "unbounded"
        if family != "gumbel":
            assert verify([0., 1.], family)["outcome"] == "invalid_input"
    for mu in (1., 2.):
        assert verify([1., 2.], "frechet", mu=mu)["outcome"] == "invalid_input"
    for sample, name in (([1., 2.], "lambda"), ([MAX/2, MAX], "sigma")):
        r = verify(sample, "frechet", mu=-MAX)
        assert r["decision"] == r["coefficients"][name]["decision"] == "out_of_range"
    assert verify(CANCEL, "gumbel", precisions=(64,))["decision"] == "inconclusive"
    assert verify(CANCEL, "gumbel")["precision"] > 96
    for line in FIXTURES.read_text().splitlines():
        replay_profile(json.loads(line))
    print(count, "oracle matches,", joint, "joint-score matches,", neighbours,
          "wrong neighbours excluded,", single, "one-pass certificates")


def benchmark():
    rng = random.Random(94)
    print("family n oracle_us verifier_us speedup")
    for n in (10, 1000, 10000):
        x = [rng.uniform(.125, 4.) for _ in range(n)]
        for family in ("weibull", "gumbel", "frechet"):
            mu = .0625 if family == "frechet" else 0.
            def timed(fn):
                runs = []
                for _ in range(5):
                    start = time.perf_counter_ns()
                    answer = fn(x, family, mu=mu)
                    runs.append((time.perf_counter_ns()-start)/1000)
                return statistics.median(runs), answer

            old, expected = timed(fit)
            new, result = timed(verify)
            assert result["decision"] == "certified" and values(result) == expected
            print(f"{family} {n} {old:.1f} {new:.1f} {old/new:.1f}", flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--bench", action="store_true")
    args = parser.parse_args()
    if not __debug__:
        raise RuntimeError("checks require assertions")
    if args.bench:
        benchmark()
    else:
        check()
