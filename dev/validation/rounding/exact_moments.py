"""Exact binary64-input normal, translated half-normal and Rayleigh targets."""
from fractions import Fraction as Q


def moments(sample, need_square):
    """Accumulate the two sums in integers on a shared dyadic grid."""
    # Binary64 denominators are powers of two, so the largest is the LCM.
    d = max(v.as_integer_ratio()[1] for v in sample)
    total = square = 0
    for v in sample:
        num, den = v.as_integer_ratio()
        t = num * (d // den)
        total += t
        if need_square:
            square += t*t
    n = len(sample)
    return Q(total, n*d), Q(square, n*d*d) if need_square else None


def targets(family, sample, held):
    """Caller checks finiteness. Each scale target stores its exact square."""
    if family == "rayleigh":
        if held:
            raise ValueError("Rayleigh requires free sigma")
        if not sample or min(sample) < 0:
            return "invalid_input", {}, "expected nonempty nonnegative data"
        if min(sample) == 0:
            return "multiple", {}, "zero likelihood for every sigma in (0, infinity)"
        _, second = moments(sample, True)
        return "singleton", {"sigma": (second/2, True)}, "half the mean square"

    location, scale = {"norm": ("mean", "sd"), "hnorm": ("mu", "sigma")}[family]
    if not held.keys() < {location, scale}:
        raise ValueError(f"expected at least one free coefficient of {family}")
    if not sample or (scale in held and held[scale] <= 0):
        return "invalid_input", {}, "expected nonempty data and positive scale"

    values = {}
    if family == "hnorm":
        endpoint = min(sample)
        center = Q(held.get(location, endpoint))
        if center > endpoint:
            return "invalid_input", {}, "observation below held endpoint"
        if scale in held:
            return "singleton", {location: (center, False)}, "sample minimum"
        mean, second = moments(sample, True)
    else:
        mean, second = moments(sample, scale not in held)
        center = Q(held[location]) if location in held else mean
        if scale in held:
            return "singleton", {location: (center, False)}, "sample mean"

    # Use the exact center, including when the free mean is between floats.
    variance = second + center*(center - 2*mean)
    if not variance:
        return "unbounded", {}, "scale collapses at the common observation"
    if location not in held:
        values[location] = (center, False)
    values[scale] = (variance, True)
    return "singleton", values, "mean squared distance from the exact center"
