"""Exact free scale targets for continuous and discrete Laplace at held location."""
from fractions import Fraction as Q


def targets(family, sample, held):
    """The caller validates finite dyadics for laplace and signed integers for dlaplace."""
    if family not in ("laplace", "dlaplace"):
        raise ValueError("expected laplace or dlaplace")
    key = "mu" if family == "laplace" else "location"
    if set(held) != {key}:
        raise ValueError("hold only " + key)
    n = len(sample)
    if n == 0:
        return "invalid_input", {}, "expected a nonempty sample"

    if family == "laplace":
        mu = Q(held[key])
        # Even one rounded difference can overflow or change a midpoint.
        distance = sum(abs(Q(x) - mu) for x in sample)
        if not distance:
            return "unbounded", {}, "all observations at held mu, sigma tends to zero"
        return "singleton", {"sigma": distance/n}, "mean absolute distance to held mu"

    distance = sum(abs(x - held[key]) for x in sample)
    if not distance:
        return "unattained", {}, "point mass at held location as scale tends to zero"

    def compare_scale(cut):
        if cut <= 0:
            return 1
        if cut >= 1:
            return -1
        # Multiply the decreasing score numerator D(1-p²)-2np by q² at p=r/q.
        r, q = cut.numerator, cut.denominator
        value = distance*(q-r)*(q+r) - 2*n*r*q
        return (value > 0) - (value < 0)

    return "singleton", {"scale": compare_scale}, "decreasing quadratic score numerator"
