"""Compare native CMP rate words to exact ratios or independent mpmath sums."""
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
    for nu, xs in ((1., []), (.5, [0, -1]), (-1., [2]), (math.inf, [1]), (math.nan, [1])):
        yield nu, xs, "invalid_input"
    for nu in (-0., 1., 2., sys.float_info.max):
        yield nu, [0, 0], "certified"
    for nu in (0., 1.):
        for xs in ([1, 3, 6], [2**53+1], [2**53+3], [2**54-1], [2**63-1]):
            yield nu, xs, "certified"
    for nu, xs in ((.5, [1]*4), (1.5, [2, 3]), (2., [0, 0, 1]),
                   (math.ulp(0.), [0, 1]), (math.nextafter(1., 2.), [2, 0]),
                   (math.pi, [1, 5, 6]), (256., [4, 5]), (2., [1024]), (4096., [0, 1])):
        yield nu, xs, "certified"
    yield 1024., [3], "out_of_range"
    yield 2., [1025], "inconclusive"
    yield 4097., [1], "inconclusive"
    yield math.ulp(0.), [1024], "inconclusive"  # slow geometric tail


def campaign():
    rng = random.Random(9033)
    for _ in range(80):
        nu = rng.uniform(.25, 5.)
        xs = [rng.randrange(21) for _ in range(rng.randint(1, 10))]
        yield nu, xs, "certified"


def sign(cut, nu, xs):
    # Independent log-gamma weights at a fixed cut, with a high precision
    # stopping heuristic. This comparison is separate from the native proof.
    with mp.workprec(256):
        c = mp.mpf(cut.numerator)/cut.denominator
        total = sum(xs)
        n = len(xs)
        logc = mp.log(c)
        terms = []
        for k in range(4096):
            p = mp.exp(k*logc-nu*mp.loggamma(k+1))
            terms.append((total-n*k)*p)
            if k*n > total and abs(terms[-1]) < mp.ldexp(total, -140):
                return mp.sign(mp.fsum(terms))
    raise AssertionError((nu, xs, cut))


def check(exe, items):
    rows = list(items)
    data = "".join(" ".join([bits(nu), *map(str, xs)])+"\n" for nu, xs, _ in rows)
    lines = subprocess.check_output([exe], text=True, input=data).splitlines()
    counts = Counter()
    for (nu, xs, status), line in zip(rows, lines, strict=True):
        counts[status] += 1
        if status != "certified":
            assert line == status, (nu, xs, line)
            if status == "out_of_range":
                assert sign(OVERFLOW, nu, xs) > 0
            continue
        result, word, domain = line.split()
        assert result == status, (nu, xs, line)
        d = decode(word)
        interval = cell(d)
        if not sum(xs) or nu in (0., 1.):
            target = Q(sum(xs), len(xs)+(sum(xs) if nu == 0 else 0))
            assert interval.decide(target, target) == status, (nu, xs, line)
        else:
            assert sign(interval.lower, nu, xs) > 0 > sign(interval.upper, nu, xs), (nu, xs, line)
        assert domain == str(int(nu != 0 or d < 1))
    return counts


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    args = parser.parse_args()
    for sample in (cases, campaign):
        print(sample.__name__, check(args.exe.resolve(), sample()))
