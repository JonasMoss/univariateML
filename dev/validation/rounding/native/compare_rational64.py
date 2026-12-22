"""Check both native rational searches against Python Fraction arithmetic."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import fatigue
from verifier import bits, nearest_cut


def reference(mode, x, mu, nu):
    if mode == 4:
        if min(x) <= mu:
            return "2"
        if min(x) == max(x):
            return "3"
        values = fatigue.fit(x, mu)
        valid = min(values) > 0
    else:
        if mode == 3:
            mu = min(x) or 0.
        if (mode == 2 and min(x) < mu) or nu <= (2 if mode == 1 else 0):
            return "2"
        n, v = len(x), Q(nu)
        k = x.count(mu)
        if v*(n-k) <= k:
            return "5" if v*(n-k) == k else "3"
        r = [(Q(y)-Q(mu))**2 for y in x]

        def score(c):
            z = (v-(2 if mode == 1 else 0))*c*c
            return (v+1)*sum(t/(z+t) for t in r)-n

        s = nearest_cut(score, positive=True)
        values = (mu, s) if mode == 3 else (s,)
        valid = s > 0
    if any(math.isinf(y) for y in values):
        return "6"
    return " ".join(["0", str(int(valid)), *map(bits, values)])


def cases():
    rng = random.Random(495)
    for mode, nu in [(0, 1), (0, 2.75), (1, 3.5), (2, 1), (2, .75), (3, 1), (3, 3), (4, 0)]:
        for _ in range(24):
            x = [rng.randint(0 if mode >= 2 else -16, 16)/8 for _ in range(rng.randint(2, 8))]
            yield mode, x, -.125 if mode == 4 else 0., nu
    tiny, top = math.ulp(0.), sys.float_info.max
    for k in (1, 3):
        yield 0, [1.], -k*2.**-53, 1
        u = 1+k*2.**-52
        yield 4, [0., 8*u], -u, 0
    for x, mu in [([1., 2., 5.], -2.**60), ([top/2, top], -top),
                  ([0., tiny], -top), ([tiny, top], 0.), ([1., 1.], 0.)]:
        yield 4, x, mu, 0
    yield 0, [top], -2.**970, 1
    yield 0, [0., 0., tiny, tiny, tiny], 0., 1
    yield 1, [1.], 0., 2
    yield 2, [-1., 1.], 0., 1
    yield 3, [-0., 0., 1.], 0., 1


if __name__ == "__main__":
    rows = list(cases())
    data = "".join(f"{mode} {len(x)} {float(mu).hex()} {float(nu).hex()} " +
                   " ".join(v.hex() for v in x) + "\n" for mode, x, mu, nu in rows)
    out = subprocess.check_output([sys.argv[1]], input=data, text=True).splitlines()
    for row, line in zip(rows, out, strict=True):
        expected = reference(*row)
        if line != expected:
            raise AssertionError((row, line, expected))
    print(len(out), "matches", Counter(line.split()[0] for line in out))
