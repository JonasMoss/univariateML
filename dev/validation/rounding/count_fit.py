"""Joint count-model pilot for #96. Only exact cut signs authorize finite fits."""
from fractions import Fraction
from functools import partial
import math

from count_nb import prob_sign, size_sign
from count_pig import shape_sign
from count_samples import classify
from verifier import bits, cell, decode

# Bound the degree and joint denominator growth of the quadratic-field test.
MAX_COUNT = 256
MAX_DEGREE_SUM = 1024
LOW, HIGH = 2.**-64, 2.**64


def _comparators(family, xs):
    if family == "pig":
        mean = Fraction(sum(xs), len(xs))

        def mean_sign(cut):
            return (mean > cut) - (mean < cut)

        return mean_sign, partial(shape_sign, xs)
    return partial(size_sign, xs), partial(prob_sign, xs)


def _regime(family, xs):
    if family not in ("pig", "nbinom"):
        raise ValueError("unknown family")
    regime = classify(xs)
    if regime == "finite" and (max(xs) > MAX_COUNT or sum(set(xs)) > MAX_DEGREE_SUM):
        return "inconclusive"
    return regime


def _round(sign, seed=None):
    """Bisect positive words, including exact ties, within the pilot budget."""
    # Both power-of-two endpoints own their outer midpoint.
    if sign(cell(LOW).lower) < 0 or sign(cell(HIGH).upper) > 0:
        raise ArithmeticError("root outside search budget")
    lo, hi = int(bits(LOW), 16), int(bits(HIGH), 16)

    def above(word):
        c = sign(cell(decode(f"{word:016x}")).upper)
        return c > 0 or (c == 0 and word % 2 == 1)

    # Only comparisons move the bracket. A native word changes the order
    # of probes, never the acceptance condition.
    if type(seed) is float and LOW <= seed <= HIGH:
        pivot = int(bits(seed), 16)
        step = 1
        if above(pivot):
            lo = pivot + 1
            while pivot + step < hi and above(pivot + step):
                lo = pivot + step + 1
                step *= 2
            hi = min(hi, pivot + step)
        else:
            hi = pivot
            while pivot - step >= lo and not above(pivot - step):
                hi = pivot - step
                step *= 2
            lo = max(lo, pivot - step + 1)
    while lo < hi:
        mid = (lo+hi)//2
        if above(mid):
            lo = mid+1
        else:
            hi = mid
    return decode(f"{lo:016x}")


def verify(family, xs, candidate):
    """Check a pair of public binary64 coefficients against the original counts."""
    regime = _regime(family, xs)
    if regime != "finite":
        return regime
    if not isinstance(candidate, tuple) or len(candidate) != 2:
        return "excluded"
    if any(type(z) is not float or not math.isfinite(z) or z <= 0 for z in candidate):
        return "excluded"
    if family == "nbinom" and candidate[1] > 1:
        return "excluded"
    if any(not LOW <= z <= HIGH for z in candidate):
        return "inconclusive"
    try:
        for sign, z in zip(_comparators(family, xs), candidate):
            c = cell(z)
            if not c.compare(sign(c.lower), sign(c.upper)):
                return "excluded"
    except ArithmeticError:
        return "inconclusive"
    return "certified"


def fit(family, xs, seed=None):
    """Return status and (mean, shape) or (size, prob) only after replay."""
    regime = _regime(family, xs)
    if regime != "finite":
        return regime, None
    try:
        if not isinstance(seed, tuple) or len(seed) != 2:
            seed = (None, None)
        pair = tuple(_round(sign, z) for sign, z in zip(_comparators(family, xs), seed))
    except ArithmeticError:
        return "inconclusive", None
    if verify(family, xs, pair) != "certified":
        raise AssertionError("search disagreed with cell verification")
    return "certified", pair
