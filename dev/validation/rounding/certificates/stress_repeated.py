"""Equal tiny shapes with ties across the median or at both ends of its gap."""

from check_six import request
import stress_even
import stress_extreme


def samples():
    for family in ("gb2", "fpareto"):
        mu = 0. if family == "gb2" else -0.5
        for design, x in [("tied", 2.), ("gap", 4.)]:
            # One change takes the sorted middle pair from (2, 2) to (2, 4).
            # The outer logs break reflection about the middle of the gap.
            data = tuple(v+mu for v in (4., 2., 16., 1., x, 2.))
            for e in (-32, -500):
                a = 2.**e
                holds = (a, a) if family == "gb2" else (a, a, mu)
                yield (e, design), request(family, data, *holds), (a, a, data, mu)


def reference(a, b, data, mu, digits=100):
    # Only a genuine gap needs the common exponential factored out.
    xs = sorted(data)
    mid = len(xs)//2
    solve = stress_extreme.reference if xs[mid-1] == xs[mid] else stress_even.reference
    return solve(a, b, data, mu, digits=digits)
