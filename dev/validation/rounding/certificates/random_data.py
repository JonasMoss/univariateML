"""Seeded extreme observations for held-shape asymmetric fits."""
import math
import random

from check_six import request
from stress_extreme import reference as _reference

FAMILIES = ("burr", "invburr", "pareto4", "gb2", "fpareto")


def _positive(rng, lo, hi):
    return math.ldexp(1 + rng.getrandbits(52) * 2.**-52, rng.randint(lo, hi))


def samples(seed=5903, count=48):
    """Vary data geometry independently of the five-family cycle."""
    rng = random.Random(seed)
    for i in range(count):
        family = FAMILIES[i % len(FAMILIES)]
        design = ("subnormal", "large", "wide", "mixed")[i % 4]
        n = rng.randint(3, 6)
        if design in ("subnormal", "large"):
            # Leave room for both a nonzero threshold and distinct observations
            # after binary64 addition, even on a binade boundary.
            base = (_positive(rng, -1074, -1024) if design == "subnormal"
                    else _positive(rng, 900, 1022))
            step = math.ulp(base)
            xs = [base + j * step for j in rng.sample(range(32), n)]
            xs.append(xs[0])
        elif design == "wide":
            xs = [_positive(rng, -1074, -900), _positive(rng, 900, 1023)]
            xs.extend(_positive(rng, -500, 500) for _ in range(n - 2))
        else:
            xs = [_positive(rng, -1074, 1023) for _ in range(n)]
        rng.shuffle(xs)
        shapes = (-4, 4) if (i // 4) % 3 == 0 else (-1074, 1023)
        a = 1. if family == "invburr" else _positive(rng, *shapes)
        b = 1. if family in ("burr", "pareto4") else _positive(rng, *shapes)
        holds = [a, b] if family in ("gb2", "fpareto") else [b if family == "invburr" else a]
        mu = 0.
        if family in ("pareto4", "fpareto"):
            mu = rng.choice((-1., 1.)) * max(math.ulp(0.), min(xs) / 2)
            holds.append(mu)
        data = tuple(x + mu for x in xs)
        if len(set(data)) < 2 or not all(math.isfinite(x) and x > mu for x in data):
            raise ValueError((seed, i, data, mu))
        yield design, request(family, data, *holds), (a, b, data, mu)


def reference(a, b, data, mu, digits=100):
    # A shifted observation minus its threshold can be exactly halfway
    # between two words. At a tiny shape m, the fitted log scale may differ
    # from this pivot's log only by O(m log(m) * log-span). Preserve that
    # correction even when both nominal precisions would round it away.
    guard = max(0, math.ceil(-math.log10(min(a, b)))) if mu else 0
    try:
        return _reference(a, b, data, mu, digits=digits + guard)
    except (ArithmeticError, ValueError):
        # A saturated start can converge to a negative power for moderate shapes.
        return _reference(a, b, data, mu, digits=digits + guard, quadratic_start=True)
