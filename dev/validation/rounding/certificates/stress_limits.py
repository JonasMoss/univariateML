"""Unequal endpoint counts, adjacent holds and intermediate unequal shapes."""
from math import inf, nextafter

from check_six import request
import stress_even
import stress_extreme


def samples():
    for family in ("gb2", "fpareto"):
        mu = 0. if family == "gb2" else -0.5

        def case(label, a, b, xs=(1., 2., 4.)):
            data = tuple(x+mu for x in xs)
            holds = (a, b) if family == "gb2" else (a, b, mu)
            return label, request(family, data, *holds), (a, b, data, mu)

        for e in (-32, -500):
            a = 2.**e
            for left in (True, False):
                xs = (2., 8., 1., 2., 16., 4.) if left else (4., 1., 16., 2., 4., .75)
                yield case(("edges", e, left), a, a, xs)
        for e in (100, 500, 1000):
            a = 2.**e
            b = nextafter(a, inf)
            for x, y in ((a, b), (b, a)):
                yield case(("adjacent", e, x < y), x, y)
        # Keep d/k appreciable but inside the finite scale range.
        for e, r in ((48, 16), (64, 24), (80, 32), (100, 40), (120, 52)):
            a = 2.**e
            b = a*(1+2.**-r)
            for x, y in ((a, b), (b, a)):
                yield case(("finite", e, x < y), x, y)
        for e in (33, 64, 128, 200, 299):
            a = 2.**e
            for x, y in ((a, 2*a), (2*a, a)):
                yield case(("intermediate", e, x < y), x, y)


def reference(a, b, data, mu, digits=100):
    solve = stress_even.reference if a == b else stress_extreme.reference
    return solve(a, b, data, mu, digits=digits)
