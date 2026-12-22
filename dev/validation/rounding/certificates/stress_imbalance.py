"""Three distinct levels with the maximum U1 multiplicity imbalance."""
from math import ulp

from check_six import request


def samples():
    # The protocol admits 64 observations. Concentrate all but two at
    # one level, with both singletons in the interior of the input order.
    u = ulp(1.)
    low = (1., 2., 4.)
    high = (4., 1., 2.)
    middle = (2., 1., 4.)
    close = (1., 1.+u, 1.+2*u)
    for family, e, design, levels in [
        ("burr", -1000, "low", low),
        ("invburr", -1000, "high", high),
        ("gb2", 500, "middle", middle),
        ("fpareto", 500, "close", close),
        ("gb2", 0, "low", low),
        ("pareto4", 0, "high", high),
        ("burr", -1000, "close", close),
        ("invburr", -1074, "middle", middle),
    ]:
        shape = 2.**e
        a = 1. if family == "invburr" else shape
        b = shape if family in ("invburr", "gb2", "fpareto") else 1.
        holds = [a, b] if family in ("gb2", "fpareto") else [shape]
        mu = -.5 if family in ("pareto4", "fpareto") else 0.
        if mu:
            holds.append(mu)
        repeated, first, second = (x+mu for x in levels)
        data = (repeated,)*17 + (first,) + (repeated,)*43 + (second,) + (repeated,)*2
        yield (e, a == b, design), request(family, data, *holds), (a, b, data, mu)
