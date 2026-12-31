"""Compare native shapes at both rounding cuts and check competing peaks."""
import argparse
from collections import Counter
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, decode


def cases():
    tiny, top = math.ulp(0.), sys.float_info.max
    for model in ("direct", "inverse"):
        for s, xs in [(1., [1.]), (2., [3., 3.]), (2., [1., 2., 3.]),
                      (1., [math.nextafter(1., 0.)]), (1., [math.nextafter(1., 2.)]),
                      (top, [tiny]), (tiny, [top]), (1., [tiny, top, 1.]),
                      (top, [math.nextafter(top, 0.)]), (tiny, [tiny, 2*tiny])]:
            yield model, s, xs, "ordinary"
        for r in (.003, .005):
            sign = -1 if model == "direct" else 1
            xs = [math.exp(sign*t) for t in (.001, r)]
            yield model, 1., xs, "high" if r == .003 else "low"
        for s, xs in [(1., []), (0., [1.]), (math.inf, [1.]), (math.nan, [1.]),
                      (1., [0.]), (1., [-1.]), (1., [math.inf]), (1., [math.nan])]:
            yield model, s, xs, "invalid_input"
        yield model, 1., [1.]*4097, "inconclusive"


def campaign():
    rng = random.Random(909)
    for model in ("direct", "inverse"):
        for n in (1, 2, 5, 10):
            for _ in range(15):
                s = 2.**rng.uniform(-800., 800.)
                xs = [s*2.**rng.uniform(-8., 8.) for _ in range(n)]
                yield model, s, xs, "ordinary"


def check(exe, samples):
    lines = [" ".join([model, bits(s), *map(bits, xs)]) for model, s, xs, _ in samples]
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    counts = Counter()
    for sample, line in zip(samples, out.splitlines(), strict=True):
        model, s, xs, kind = sample
        if kind in ("invalid_input", "inconclusive"):
            assert line == kind+" 0"
            counts[kind] += 1
            continue
        assert line.startswith("certified ") and line.endswith(" 1"), (sample, line)
        a = decode(line.split()[1])
        c = cell(a)
        y = [mp.log(mp.mpf(x)/s) if model == "direct" else mp.log(mp.mpf(s)/x) for x in xs]

        def score(t):
            return sum(2/t + z - mp.log1p(mp.exp(t*z)) -
                       (1+t)*z/(1+mp.exp(-t*z)) for z in y)

        def height(t):
            return sum(2*mp.log(t)+t*z-(1+t)*mp.log1p(mp.exp(t*z)) for z in y)

        lo, hi = (mp.mpf(q.numerator)/q.denominator for q in (c.lower, c.upper))
        assert score(lo) > 0 > score(hi), (sample, a)
        if kind in ("high", "low"):
            low = mp.findroot(score, (2, 4))
            high = mp.findroot(score, (6500, 10000), solver="bisect", maxsteps=300)
            assert (height(high) > height(low)) == (kind == "high")
            assert lo < (high if kind == "high" else low) < hi
        counts["certified"] += 1
    print(len(samples), counts)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    with mp.workprec(256):
        check(args.exe.resolve(), list(campaign() if args.campaign else cases()))
