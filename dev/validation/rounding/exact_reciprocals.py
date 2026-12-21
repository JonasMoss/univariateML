"""Exact public MLEs for exponential, inverse exponential and inverse Gaussian."""

import math
from fractions import Fraction


def _reciprocal_sum(sample, lo, hi):
    # Different odd mantissas can produce large, nearly coprime denominators.
    # Merge subtrees of comparable sizes instead of repeatedly growing one sum.
    if hi - lo <= 16:
        total = Fraction(0)
        for i in range(lo, hi):
            numerator, denominator = sample[i].as_integer_ratio()
            total += Fraction(denominator, numerator)
        return total
    mid = (lo + hi) // 2
    return _reciprocal_sum(sample, lo, mid) + _reciprocal_sum(sample, mid, hi)


def targets(family, sample, held):
    """Return the maximizing free coefficients before any binary64 rounding."""
    if family not in ("exp", "invexp", "invgauss"):
        raise ValueError("unknown reciprocal family")
    if held and (family != "invgauss" or set(held) not in ({"mean"}, {"shape"})):
        raise ValueError("expected at least one free coefficient and a valid held mask")
    if not sample or not all(map(math.isfinite, sample)):
        return "invalid_input", {}, "expected a nonempty finite sample"
    if any(not math.isfinite(v) or v <= 0 for v in held.values()):
        return "invalid_input", {}, "held mean and shape must be finite and positive"

    n = len(sample)
    if family == "exp":
        if min(sample) < 0:
            return "invalid_input", {}, "expected nonnegative observations"
        total = sum(map(Fraction, sample))
        if not total:
            return "unbounded", {}, "all observations are zero and rate diverges"
        return "singleton", {"rate": (n / total, False)}, "inverse arithmetic mean"

    if min(sample) <= 0:
        return "invalid_input", {}, "expected strictly positive observations"
    if family == "invexp":
        scale = n / _reciprocal_sum(sample, 0, n)
        return "singleton", {"scale": (scale, False)}, "harmonic mean"

    total = sum(map(Fraction, sample))
    values = {}
    if "mean" in held:
        mean = Fraction(held["mean"])
    else:
        mean = total / n
        values["mean"] = (mean, False)
    if "shape" in held:
        return "singleton", values, "arithmetic mean at fixed shape"

    # Expand sum (x - mean)^2 / (mean^2 x). Exact arithmetic preserves the
    # entire residual even when the fitted mean lies between adjacent inputs.
    residual = _reciprocal_sum(sample, 0, n) + (total / mean - 2*n) / mean
    if not residual:
        return "unbounded", {}, "all observations equal the mean and shape diverges"
    values["shape"] = (n / residual, False)
    return "singleton", values, "shape at the exact held or fitted mean"
