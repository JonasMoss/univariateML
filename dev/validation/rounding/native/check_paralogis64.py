"""Independent comparisons for both orientations of the paralogistic pilot."""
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
    tiny, top = math.ulp(0.), sys.float_info.max
    for model in ("direct", "inverse"):
        for mode, a in (("joint", 0.), ("shape", 1.25)):
            for xs in ([1., 2.], [.25, .5, 10., 20.], [1., 2., 2., 5.], [3.], [1., 1.],
                       [1., math.nextafter(1., 2.)], [tiny, 2*tiny], [top/2, top],
                       [math.nextafter(top, 0.), top], [1., 2.**40], [1., 2.**100], [], [1., -1.],
                       [0.], [math.nan], [math.inf], [1., 2.]*2049):
                yield model, mode, a, xs
        for a in (0., -1., math.inf, math.nan):
            yield model, "shape", a, [1., 2.]
        for a, x in ((.5, top), (2., top), (.5, tiny), (.5, 2*tiny), (.5, 6*tiny)):
            yield model, "shape", a, [x]
        yield model, "shape", 1., [tiny, top]
        yield model, "shape", 1., [top, top]


def campaign():
    rng = random.Random(9051)
    for _ in range(40):
        xs = [2**rng.uniform(-6., 6.) for _ in range(rng.choice((2, 4, 7, 12)))]
        a = rng.uniform(.25, 5.)
        for model in ("direct", "inverse"):
            yield model, "joint", 0., xs
            yield model, "shape", a, xs


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def joint(y, direction):
    # Start at reciprocal standard deviation and place the mode at the log
    # sample mean, independently of the proposed binary64 words.
    n = len(y)
    center = mp.fsum(y)/n
    sd = mp.sqrt(mp.fsum((t-center)**2 for t in y)/n)
    z = [(t-center)/sd for t in y]

    def equations(log_width, offset):
        width = mp.exp(log_width)
        shape = width/sd
        r = [width*t-mp.log(shape)-offset for t in z]
        u = [1-(1+shape)*mp.sigmoid(t) for t in r]
        return mp.fsum(u), 2*n+mp.fsum(t*v-shape*mp.log1p(mp.exp(t)) for t, v in zip(r, u))

    log_width, offset = mp.findroot(equations, (0, 0), tol=mp.mpf(2)**-200)
    a = mp.exp(log_width)/sd
    theta = center+(mp.log(a)+offset)/a
    return a, mp.exp(direction*theta)


def reference(model, mode, held, xs, words):
    if (not xs or any(not math.isfinite(x) or x <= 0 for x in xs) or
            mode == "shape" and (not math.isfinite(held) or held <= 0)):
        return "invalid_input"
    if len(xs) > 4096:
        return "inconclusive"
    direction = 1 if model == "direct" else -1
    if mode == "joint":
        if min(xs) == max(xs):
            return "unbounded"
        y = [direction*mp.log(x) for x in xs]
        mean = mp.fsum(y)/len(y)
        if mp.fsum(abs(t-mean) for t in y) >= 11*len(y) and max(y)-min(y) >= 60:
            return "inconclusive"
        pair = joint(y, direction)
        if max(pair) >= OVERFLOW.numerator:
            return "out_of_range"
        for word, value in zip(words, pair, strict=True):
            c = cell(decode(word))
            assert real(c.lower) < value < real(c.upper), (word, value)
    else:
        # The log-scale derivative has the sign of target minus cut.
        def score(cut):
            if cut <= 0:
                return 1
            if held == 1 and len(xs) == 2:
                return Q(xs[0])*Q(xs[1])-cut*cut
            if held == .5 and len(xs) == 1:
                return Q(xs[0])*Q(4)**(-direction)-cut
            a = mp.mpf(held)
            ratios = [mp.power(mp.mpf(x)/real(cut), direction*a) for x in xs]
            return direction*mp.fsum((a*t-1)/(t+1) for t in ratios)

        if score(OVERFLOW) >= 0:
            return "out_of_range"
        word, = words
        c = cell(decode(word))
        assert c.compare(score(c.lower), score(c.upper)), (model, held, xs, word)
    return "certified"


def check(exe, samples):
    items = list(samples)
    lines = [" ".join([model, mode, bits(a), *map(bits, xs)]) for model, mode, a, xs in items]
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    counts = Counter()
    with mp.workprec(320):
        for item, line in zip(items, out.splitlines(), strict=True):
            status, *words, domain = line.split()
            assert status == reference(*item, words), (item, line)
            assert bool(words) == (status == "certified")
            assert int(domain) == (bool(words) and all(decode(w) > 0 for w in words))
            counts[status] += 1
    print(len(items), counts)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    check(args.exe.resolve(), campaign() if args.campaign else cases())
