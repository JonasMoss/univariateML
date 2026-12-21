"""Pareto and power targets for sorted binary64 samples at caller precision."""
from fractions import Fraction as Q

from flint import arb

from held import dyadic


def targets(family, sample, held):
    """Return free coefficients only. Endpoint monotonicity applies for every shape."""
    if family == "pareto":
        endpoint, shape = "b", "a"
        extreme = sample[0]
    elif family == "power":
        endpoint, shape = "alpha", "beta"
        extreme = sample[-1]
    else:
        raise ValueError("expected pareto or power")
    if len(held) > 1 or not held.keys() <= {endpoint, shape}:
        raise ValueError("expected at most one held parameter")

    bound = held.get(endpoint, extreme)
    if sample[0] <= 0:
        return "invalid_input", {}, "expected strictly positive observations"
    if (family == "pareto" and bound > extreme) or (family == "power" and bound < extreme):
        return "invalid_input", {}, "zero likelihood outside the held endpoint"

    values = {} if endpoint in held else {endpoint: Q(extreme)}
    if shape in held:
        return "singleton", values, "sample endpoint"
    if sample[0] == sample[-1] == bound:
        return "unbounded", {}, "all observations at endpoint, shape diverges"

    # Use a nonnegative increment in both orientations. Preserve the dyadic
    # gap even when rounded logs coincide or the direct ratio would overflow.
    total = arb(0)
    b = Q(bound)
    for x in sample:
        if x != bound:
            gap = abs(Q(x) - b)
            total += (dyadic(gap) / arb(min(x, bound))).log1p()
    values[shape] = len(sample) / total
    return "singleton", values, "reciprocal mean log distance to endpoint"
