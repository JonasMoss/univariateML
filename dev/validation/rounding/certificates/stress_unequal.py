"""Simultaneously vary both held shapes of GB2 and F-Pareto."""
import sys

from check_six import request


def samples():
    # Comparable small shapes require the interior quantile of the log
    # excesses. Opposite extremes test binary shifts near the tail cutoff.
    for design, lo, hi in [
        ("small", 2.**-500, 1.5*2.**-500),
        ("opposite", 2.**-1000, sys.float_info.max),
        ("large", 2.**16, 2.**500),
        ("largest", 2.**32, sys.float_info.max),
    ]:
        for a, b in [(lo, hi), (hi, lo)]:
            for family in ("gb2", "fpareto"):
                mu = 0. if family == "gb2" else -0.5
                data = tuple(x+mu for x in (1., 2., 8.))
                holds = (a, b) if family == "gb2" else (a, b, mu)
                q = request(family, data, *holds)
                yield (design, a < b, family), q, (a, b, data, mu)
