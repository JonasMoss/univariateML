"""Independent cut comparisons for CMB with held size and dispersion."""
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


def cases():
    yield 0, 1, [0, 0]
    yield 1, -math.ulp(0.), [1, 1, 0]
    yield 10000000, 1, [1, 2, 10000000]
    yield 10000000, 3, [0, 10000000]
    yield 10, 0, [0]
    yield 10, -2, [10, 10]
    for nu in (-7, -0.3, 0, 1, 1.5, 3, math.ulp(0.)):
        yield 8, nu, [1, 2, 3, 8, 8]
        yield 5, nu, [3]
    # The score at p=2^-1075 nearly cancels for nu=1075.
    for nu in (1074, 1075, 1076):
        yield 2, nu, [0, 1]
        yield 2, nu, [1, 2]
    yield 4096, 0, [2000]
    yield 4097, 0, [1]
    yield 10, -65537, [1]
    for n, nu, xs in [(-1, 0, [0]), (10000001, 0, [0]), (2, 0, [-1]), (2, 1, [3]),
                      (1, 0, []), (0, 0, [1]), (2, math.inf, [0]), (2, math.nan, [1])]:
        yield n, nu, xs


def campaign():
    rng = random.Random(905)
    for n in (1, 2, 7, 16, 64, 127):
        for i in range(20):
            nu = rng.choice([-2, 0, 1, 2]) if i < 8 else rng.uniform(-5, 8)
            yield n, nu, [rng.randrange(n+1) for _ in range(rng.randint(1, 16))]


def compare(n, nu, xs, cut):
    if cut <= 0:
        return 1
    if cut >= 1:
        return -1
    m, total = len(xs), sum(xs)
    if n == 1 or nu == 1 or 2*total == n*m:
        return Q(total, n*m)-cut
    # Evaluate the original mass without Horner evaluation or an odds transform.
    if n <= 128 and int(nu) == nu:
        return sum((total-m*j)*Q(math.comb(n,j))**int(nu) * cut**j * (1-cut)**(n-j)
                   for j in range(n+1))
    with mp.workprec(320):
        p = mp.mpf(cut.numerator)/cut.denominator
        a = [(total-m*j)*(mp.power(math.comb(n,j),nu) if nu else 1)*p**j*(1-p)**(n-j) for j in range(n+1)]
        score = mp.fsum(a)
        assert abs(score) > mp.fsum(map(abs, a))*mp.eps*1000
        return mp.sign(score)


def check(exe, requests):
    rows = list(requests)
    data = "".join(" ".join([str(n), bits(nu), *map(str,xs)])+"\n" for n,nu,xs in rows)
    lines = subprocess.check_output([exe], text=True, input=data).splitlines()
    counts = Counter()
    for (n, nu, xs), line in zip(rows, lines, strict=True):
        status, *rest = line.split()
        if (not xs or not 0 <= n <= 10000000 or not math.isfinite(nu)
                or not all(0 <= x <= n for x in xs)):
            assert line == "invalid_input"
        elif n == 0:
            assert line == "multiple"
        elif (n, nu) in [(4097, 0), (10, -65537)]:
            assert line == "inconclusive"
        else:
            assert status == "certified" and len(rest) == 1, (n,nu,xs,line)
            p = decode(rest[0])
            assert 0 <= p <= 1 and math.copysign(1,p) == 1
            if sum(xs) in (0, n*len(xs)):
                assert p == xs[0]/n
            else:
                c = cell(p)
                assert c.compare(compare(n,nu,xs,c.lower), compare(n,nu,xs,c.upper)), (n,nu,xs,line)
        counts[status] += 1
    print(len(rows), counts)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    check(args.exe.resolve(), campaign() if args.campaign else cases())
