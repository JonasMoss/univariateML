"""Simultaneously enormous unequal shape parameters on three excesses."""
from check_six import request
from stress_extreme import reference as reference


def samples():
    for exponent in (501, 1000):
        lo, hi = 2.**500, 2.**exponent
        for a, b in [(lo, hi), (hi, lo)]:
            for family in ("gb2", "fpareto"):
                mu = 0. if family == "gb2" else -0.5
                data = tuple(x+mu for x in (1., 2., 4.))
                holds = (a, b) if family == "gb2" else (a, b, mu)
                q = request(family, data, *holds)
                yield (exponent, a < b, family), q, (a, b, data, mu)
