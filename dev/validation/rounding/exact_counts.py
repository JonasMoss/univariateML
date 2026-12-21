"""Exact conditional probability and rate targets for count observations."""
import math
from fractions import Fraction as Q


def _nonnegative(v, *, integer=True):
    # Never pass an integer through binary64, even to check finiteness.
    if isinstance(v, int):
        return v >= 0
    return (isinstance(v, float) and math.isfinite(v) and v >= 0
            and (not integer or v.is_integer()))


def targets(family, sample, held):
    """Return the maximizing set or the unique free rational coefficient."""
    if family not in ("pois", "geom", "binom", "nbinom"):
        raise ValueError("unsupported count model")
    sized = family in ("binom", "nbinom")
    if set(held) != ({"size"} if sized else set()):
        raise ValueError("hold only size for binom and nbinom, nothing for pois and geom")
    if not sample or not all(map(_nonnegative, sample)):
        return "invalid_input", {}, "expected nonempty nonnegative integer counts"

    n = len(sample)
    total = sum(map(int, sample))
    if family == "pois":
        return "singleton", {"lambda": (Q(total, n), False)}, "sample mean"
    if family == "geom":
        return "singleton", {"prob": (Q(n, n+total), False)}, "success fraction"

    size = held["size"]
    if not _nonnegative(size, integer=family == "binom"):
        return "invalid_input", {}, "invalid held size"
    if size == 0:
        if total:
            return "invalid_input", {}, "size zero permits only zero counts"
        interval = "[0,1]" if family == "binom" else "(0,1]"
        return "multiple", {}, "size zero, every prob in " + interval
    if family == "binom":
        if max(sample) > size:
            return "invalid_input", {}, "count exceeds held size"
        return "singleton", {"prob": (Q(total, n*int(size)), False)}, "success fraction"

    # A fractional held size is an exact dyadic, including subnormals.
    mass = n*Q(size)
    return "singleton", {"prob": (mass/(mass+total), False)}, "held size over size plus mean"
