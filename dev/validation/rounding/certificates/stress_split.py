"""Exact interior quantile splits with unequal held shapes."""
from check_six import request
from stress_even import reference as reference


def samples():
    # Three levels make ratios 1:2 and 2:1 split after one and two levels.
    for family in ("gb2", "fpareto"):
        mu = 0. if family == "gb2" else -0.5
        data = tuple(x+mu for x in (8., 1., 2.))
        for e in (-32, -500):
            small = 2.**e
            for a, b in ((small, 2*small), (2*small, small)):
                holds = (a, b) if family == "gb2" else (a, b, mu)
                yield (e, a < b, family), request(family, data, *holds), (a, b, data, mu)
