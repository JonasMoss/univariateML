"""Rational certificate for the first held-beta switch on (7, 8, 13).

Run with Python 3 and python-flint 0.9.0. No floating-point operations.
"""
from functools import lru_cache
from math import comb, prod

from flint import fmpq as Q

X = (7, 8, 13)
STOP = 128


def check(value):
    if not value:
        raise ArithmeticError("failed rational bound")


def harmonic(a, n):
    return sum(1 / (a + j) for j in range(n))


def successes(a):
    return sum(harmonic(a, x) for x in X)


def score(n, a, b):
    return successes(a) - 3 * harmonic(a + b, n)


@lru_cache(None)
def bracket(n, b, bits=20):
    lo, hi = Q(0), Q(8)
    check(score(n, hi, b) < 0)
    for _ in range(bits):
        mid = (lo + hi) / 2
        if score(n, mid, b) > 0:
            lo = mid
        else:
            hi = mid
    check(lo > 0)
    return lo, hi


def slope(n, a, b):
    # At the optimizing alpha the common normalizer drops out.
    return sum(harmonic(b, n - x) for x in X) - successes(a)


def cover(left, right):
    # The optimizing alpha increases with beta.
    low14 = bracket(14, left)[0]
    high13 = bracket(13, right)[1]
    check(slope(14, low14, right) > slope(13, high13, left))
    for n in range(15, STOP + 1):
        # Bound L_n / L_{n-1} at the size-n optimum. A single
        # positive score suffices to certify a lower bound on alpha.
        numerator = prod(n * (1 + (right - 1) / (n - x)) for x in X)
        a = Q(1, 64)
        while numerator >= (n + a + left - 1)**3:
            a += Q(1, 64)
        check(score(n, a, left) > 0)


def rising(a, n):
    return prod(a + j for j in range(n))


def likelihood(n, a, b, denom_a):
    return prod(comb(n, x) * rising(a, x) * rising(b, n - x)
                for x in X) / rising(denom_a + b, n)**3


def bounds(n, b):
    lo, hi = bracket(n, b, 80)
    return likelihood(n, lo, b, hi), likelihood(n, hi, b, lo)


if __name__ == "__main__":
    check(STOP + 1 - max(X) > max(X) * Q(3, 2) * harmonic(Q(1), STOP + 1))
    for j in range(192):
        cover(1 + Q(j, 128), 1 + Q(j + 1, 128))
    print("192 beta intervals verified")
    lo = Q(211821697197, 10**11)
    hi = Q(211821697199, 10**11)
    check(bounds(13, lo)[0] > bounds(14, lo)[1])
    check(bounds(14, hi)[0] > bounds(13, hi)[1])
    print(lo, "< beta_* <", hi)
