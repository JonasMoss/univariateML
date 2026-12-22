#!/usr/bin/env python3
"""mpmath references for beta tails and quantiles with two large shapes.

Prints the rows used by the test "beta: two large shapes" in the beta
family's test.cpp. The tail is the integral of the exact density in log odds,
with working precision that covers the cancellation in log Gamma.

Usage: references.py
"""
import mpmath as mp

SHAPES = [(1e5, 1e5), (1.5e5, 4e8), (1e10, 1e10), (3e12, 1e12), (1e18, 1e18), (1e20, 1e10), (1e20, 3e20), (1e14, 1e20)]
PROBABILITIES = [1e-300, 1e-10, 0.3]


def lower_tail(a, b, t):
    """Lower tail and log-odds density at the log odds t, for t below log(a/b)."""
    n = a + b
    constant = mp.loggamma(n) - mp.loggamma(a) - mp.loggamma(b)

    def density(s):
        return mp.exp(constant + a * s - n * mp.log1p(mp.exp(s)))

    x = mp.exp(t) / (1 + mp.exp(t))
    unit = 1 / max(abs(n * x - a), mp.sqrt(n * x * (1 - x)))
    top = density(t)
    knots = [0, 1, 2, 3, 5, 7, 10, 14, 20, 30, 45, 70, 110]
    return mp.quad(lambda y: density(t - y * unit) / top, knots) * unit * top, top


def quantile(p, a, b):
    """Newton on log P in log odds, which is concave there."""
    t = mp.log(a / b) - mp.sqrt((1 / a + 1 / b) * 2 * -mp.log(p))
    for _ in range(100):
        tail, density = lower_tail(a, b, t)
        step = (mp.log(p) - mp.log(tail)) * tail / density
        t += step
        if abs(step) < mp.mpf(10) ** -30 * mp.sqrt(1 / a + 1 / b):
            return mp.exp(t) / (1 + mp.exp(t))
    raise ArithmeticError("Newton did not converge")


for shape1, shape2 in SHAPES:
    for p in PROBABILITIES:
        with mp.workdps(45 + int(2 * mp.log10(shape1 + shape2))):
            a, b = mp.mpf(shape1), mp.mpf(shape2)
            x = float(quantile(mp.mpf(p), a, b))
            at = mp.mpf(x)
            tail = "NAN" if at == 1 else repr(float(mp.log(lower_tail(a, b, mp.log(at / (1 - at)))[0])))
        print(f"      {{{shape1:g},{shape2:g},{p:g},{x!r},{tail}}},")
