"""Independent high-precision comparisons for fixed-minimum Pareto III."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import OVERFLOW, bits, cell, decode


def cases():
    top, tiny = sys.float_info.max, math.ulp(0.)
    for mode, v in (("joint", 0.), ("scale", 1.), ("shape", 1.5)):
        for mu, xs in [(-3., [-2., 0., 2.]), (1., [1.25, 2., 5.]),
                       (0., [tiny, 2*tiny]), (0., [tiny, 1., top]),
                       (-2.**100, [0., 1., 3.]), (0., [1., math.nextafter(1., 2.)]),
                       (0., [1., 1.]), (0., [2.]), (0., []), (0., [0., 1.]),
                       (1., [-1.]), (0., [math.inf]), (math.nan, [1.]),
                       (0., [1., 2.]*2049)]:
            yield mode, mu, v, xs
    for mode in ("shape", "scale"):
        for v in (0., -1., math.nan, math.inf):
            yield mode, 0., v, [1., 2.]
    # Geometric centers exactly half way between normal words.
    for mu in (-2.**-53, -3*2.**-53):
        yield "shape", mu, 1., [1.]
    yield "shape", -top, 1., [top]
    yield "joint", -top, 0., [0., top]
    yield "joint", -2.**1023, 0., [0., 1.]
    # Exact excesses differ from the held scale by less than one ULP.
    for x in (.25, 1., 2.):
        yield "scale", -2.**1023, 2.**1023, [x]


def campaign():
    rng = random.Random(903)
    for _ in range(40):
        mu = rng.uniform(-3., 3.)
        xs = [mu+2**rng.uniform(-8., 8.) for _ in range(rng.choice([2, 4, 7, 12]))]
        yield "joint", mu, 0., xs
        yield "shape", mu, rng.uniform(.25, 4.), xs
        yield "scale", mu, rng.uniform(.25, 4.), xs


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def reference(mode, mu, v, xs, words):
    if (not xs or not math.isfinite(mu) or any(not math.isfinite(x) or x <= mu for x in xs)
            or mode != "joint" and (not math.isfinite(v) or v <= 0)):
        return "invalid_input"
    if len(xs) > 4096:
        return "inconclusive"
    y = sorted(Q(x)-Q(mu) for x in xs)
    if (mode == "joint" and y[0] == y[-1] or
            mode == "scale" and y[0] == y[-1] == v):
        return "unbounded"
    n = len(y)
    product = y[0]*y[-1]
    symmetric = all(a*b == product for a, b in zip(y, reversed(y)))
    if mode == "joint":
        # Solve for location and scale in a normalized logistic model.
        delta = [mp.log1p(real((t-y[0])/y[0])) for t in y]
        width = delta[-1]
        z = [t/width for t in delta]

        def equations(loc, spread):
            r = [(t-loc)/spread for t in z]
            w = [mp.tanh(t/2) for t in r]
            return sum(w), sum(a*b for a, b in zip(w, r))-n

        mean = mp.fsum(z)/n
        sd = mp.sqrt(mp.fsum((t-mean)**2 for t in z)/n)
        loc, spread = mp.findroot(equations, (mean, sd/2), maxsteps=40)
        assert spread > 0
        shape = 1/(width*spread)
        scale = real(y[0])*mp.exp(loc*width)
        if max(shape, scale) >= real(OVERFLOW):
            return "out_of_range"
        a, s = map(decode, words)
        c = cell(a)
        assert real(c.lower) < shape < real(c.upper)
        if not symmetric:
            c = cell(s)
            assert real(c.lower) < scale < real(c.upper)
    if mode != "scale" and symmetric:
        if product >= OVERFLOW**2:
            return "out_of_range"
        c = cell(decode(words[-1]))
        assert c.compare(product-c.lower**2, product-c.upper**2)
    elif mode != "joint":
        def score(cut):
            if cut <= 0:
                return 1
            if mode == "shape":
                return sum(mp.tanh(v*mp.log(real(t/cut))/2) for t in y)
            z = [real(cut)*(mp.log1p(real(t/Q(v)-1)) if t > Q(v)/2
                            else mp.log(real(t/Q(v)))) for t in y]
            return n-sum(t*mp.tanh(t/2) for t in z)

        if score(OVERFLOW) >= 0:
            return "out_of_range"
        c = cell(decode(words[0]))
        assert score(c.lower) > 0 and score(c.upper) < 0
    return "certified"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    samples = list(campaign() if args.campaign else cases())
    lines = [" ".join([m, bits(mu), bits(v), *map(bits, xs)]) for m, mu, v, xs in samples]
    out = subprocess.check_output([args.exe.resolve()], input="\n".join(lines)+"\n", text=True)
    counts = Counter()
    with mp.workprec(320):
        for sample, line in zip(samples, out.splitlines(), strict=True):
            status, *words, domain = line.split()
            try:
                assert reference(*sample, words) == status
                count = 2 if sample[0] == "joint" else 1
                assert len(words) == (count if status == "certified" else 0)
                assert int(domain) == (bool(words) and all(decode(w) > 0 for w in words))
            except Exception as exc:
                raise AssertionError((sample, line)) from exc
            counts[status] += 1
    print(len(samples), counts)
