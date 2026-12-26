"""Check held folded-normal fits at adjacent dyadic cuts."""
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
from verifier import bits, cell, decode

TINY, TOP = math.ulp(0.), sys.float_info.max


def cases(campaign):
    if campaign:
        rng = random.Random(4538)
        for _ in range(120):
            scale = math.ldexp(1., rng.randint(-1074, 1018))
            xs = [rng.randrange(32)*scale for _ in range(rng.randrange(1, 14))]
            yield 'mu', rng.randrange(32)*scale, xs
            yield 'sigma', rng.randrange(1, 25)*scale, xs
        return
    for kind in ('mu', 'sigma'):
        for fixed, xs in [(-1., [1.]), (math.inf, [2.]), (math.nan, [2.]),
                          (1., []), (1., [-1.]), (1., [math.nan]), (1., [math.inf]),
                          (0., [0.]), (0., [1.]), (1., [0.]), (1., [1.]),
                          (1., [2.]), (2., [1., 2., 3.]), (1., [1., 2., 0.]),
                          (TINY, [TINY]), (TINY, [2*TINY]), (TOP, [TOP]),
                          (TOP, [TINY, 0., TOP]), (TINY, [TOP]), (1., [0.]*4097)]:
            yield kind, fixed, xs
    yield 'sigma', 1., [0., 0., 0., 2.]
    yield 'sigma', 1., [0., 0., TINY, 2.]
    yield 'sigma', 1., [math.nextafter(1., 2.)]
    yield 'sigma', TINY, [math.nextafter(1., 2.), 1.]
    yield 'sigma', TINY, [math.nextafter(1., 2.), 1.+2.**-51]
    yield 'mu', 0., [TINY, 0., 0., 0.]
    yield 'mu', 0., [3*TINY, 0., 0., 0.]
    yield 'mu', TINY, [2*TINY, TINY, TINY, TINY]
    yield 'mu', 1., [math.nextafter(1., 2.), 1., 1., 1.]
    # RMS residual exactly halfway between two words. The reflected term
    # is far too small to resolve numerically, but strictly positive.
    m = sys.float_info.min
    yield "mu", m, [m+TINY, m, m, m]


def real(v):
    return mp.mpf(v.numerator)/v.denominator


def check(row, line):
    kind, fixed, xs = row
    if (not xs or not all(math.isfinite(x) and x >= 0 for x in [fixed]+xs)
            or (kind == 'sigma' and not fixed)):
        return 'invalid'
    if len(xs) > 4096:
        return 'deferred'
    if kind == 'mu' and all(x == fixed for x in xs):
        return 'unbounded'
    _, domain, word = line.split()
    result = decode(word)
    assert result >= 0 and not word.startswith('8')
    assert int(domain) == (kind == 'sigma' or result > 0)
    n = len(xs)
    h = Q(fixed)
    data = list(map(Q, xs))
    if kind == 'sigma' and sum(x*x for x in data) <= n*h*h:
        assert result == 0
        return 'certified'

    def sign(c):
        if c == 0:
            return 1
        mu, sigma = (h, c) if kind == 'mu' else (c, h)
        if kind == 'sigma' and sum(data) <= n*mu:
            return -1
        if kind == 'mu':
            diff = sum((x-mu)**2 for x in data)-n*sigma**2
            if not mu or not any(data):
                return (diff > 0)-(diff < 0)
            if diff == 0:
                return 1
        # Differentiate the log of the two-component density by taking
        # the posterior-weighted mean of the parent normal scores.
        for precision in (256, 4800):
            with mp.workprec(precision):
                values = []
                for x in data:
                    p = mp.exp(-real(2*x*mu/sigma**2))
                    a, b = x-mu, -x-mu
                    if kind == 'mu':
                        a, b = a*a-sigma**2, b*b-sigma**2
                    values.append((real(a)+p*real(b))/(1+p))
                total = mp.fsum(values)
                if total and abs(total) > mp.eps*mp.fsum(map(abs, values))*1024:
                    return mp.sign(total)
        raise ValueError(row)

    c = cell(result)
    assert c.compare(sign(c.lower), sign(c.upper)), (row, line)
    return 'certified'


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('exe', type=Path)
    parser.add_argument('--campaign', action='store_true')
    args = parser.parse_args()
    rows = list(cases(args.campaign))
    data = ''.join(' '.join([kind, bits(h), *map(bits, xs)])+'\n' for kind, h, xs in rows)
    lines = subprocess.check_output([args.exe.resolve()], text=True, input=data).splitlines()
    for row, line in zip(rows, lines, strict=True):
        assert line.split()[0] == check(row, line), (row, line)
    print(len(rows), Counter(line.split()[0] for line in lines))
