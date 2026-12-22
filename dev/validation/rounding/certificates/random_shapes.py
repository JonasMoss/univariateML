"""Random held GB2 and F-Pareto shapes with ordinary positive excesses."""
from math import ldexp
from random import Random

from check_six import request
from stress_extreme import reference

__all__ = ["samples", "reference"]


def _shape(rng, exponent):
    # Draw only bits that survive in binary64, including for subnormals.
    bits = min(52, exponent + 1074)
    return ldexp((1 << bits) + rng.getrandbits(bits), exponent - bits)


def samples(seed=5901, count=48):
    rng = Random(seed)
    for i in range(count):
        family = ("gb2", "fpareto")[i % 2]
        design = ("independent", "comparable", "opposite", "edge")[i // 2 % 4]
        e = rng.randint(-1074, 1023)
        if design == "independent":
            f = rng.randint(-1074, 1023)
        elif design == "comparable":
            f = e
        else:
            low = rng.randint(-1074, -1023)
            high = rng.randint(972, 1023)
            if design == "opposite":
                e, f = (high, low) if rng.getrandbits(1) else (low, high)
            else:
                e = f = high if i // 8 % 2 else low
        a, b = _shape(rng, e), _shape(rng, f)
        mu = -0.5 if family == "fpareto" else 0.
        # Disjoint unit bins guarantee distinct observations. The shift is exact.
        data = tuple(j + ldexp(rng.getrandbits(48), -48) + mu
                     for j in range(1, rng.randint(3, 6) + 1))
        holds = (a, b, mu) if family == "fpareto" else (a, b)
        yield design, request(family, data, *holds), (a, b, data, mu)
