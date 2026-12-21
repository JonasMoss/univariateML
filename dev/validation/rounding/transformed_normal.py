"""Log-normal and logit-normal targets at the caller's Arb precision."""
import math
from fractions import Fraction

from flint import arb


def _gap(x, origin, odds):
    """Difference of transformed observations without subtracting two logs."""
    if x == origin:
        return arb(0)
    lo, hi = min(x, origin), max(x, origin)
    delta = arb(hi) - arb(lo)
    gap = (delta / arb(lo)).log1p()
    if odds:
        gap += (delta / (1 - arb(hi))).log1p()
    return gap if x > origin else -gap


def _product_is_one(sample, odds):
    """Exact zero test for the sum of logs or log odds."""
    if not odds:
        # Odd factors of dyadic numerators cannot cancel powers of two.
        power = 0
        for x in sample:
            m, e = math.frexp(x)
            if m != .5:
                return False
            power += e - 1
        return power == 0

    # x/(1-x) = p/(q-p). Multiply with a balanced tree, avoiding the
    # intermediate binary64 subtraction and any rounding of the odds.
    pairs = [(p, q-p) for p, q in (x.as_integer_ratio() for x in sample)]
    while len(pairs) > 1:
        level = [(a*c, b*d) for (a, b), (c, d) in zip(pairs[::2], pairs[1::2])]
        if len(pairs) % 2:
            level.append(pairs[-1])
        pairs = level
    return pairs[0][0] == pairs[0][1]


def targets(family, sample, held):
    """Sorted nonempty inputs and valid finite holds are checked by the caller."""
    loc, scale, zero = {"lnorm": ("meanlog", "sdlog", 1.),
                        "logitnorm": ("mu", "sigma", .5)}[family]
    odds = family == "logitnorm"
    if sample[0] <= 0 or (odds and sample[-1] >= 1):
        return "invalid_input", {}, "outside the open observation support"
    if scale not in held and sample[0] == sample[-1]:
        # exp(nonzero dyadic) is transcendental, while x and its odds are rational.
        if loc not in held or (held[loc] == 0 and sample[0] == zero):
            return "unbounded", {}, "scale collapses at a common transformed value"

    n = len(sample)
    values = {}
    if loc in held:
        offsets = [_gap(x, zero, odds) for x in sample]
        shift = arb(held[loc])
    else:
        anchor = sample[n//2]
        offsets = [_gap(x, anchor, odds) for x in sample]
        shift = sum(offsets, arb(0)) / n
        mean = _gap(anchor, zero, odds) + shift
        if mean.contains(0) and _product_is_one(sample, odds):
            values[loc] = Fraction(0)
        else:
            values[loc] = mean
    if scale not in held:
        square = arb(0)
        for offset in offsets:
            residual = offset - shift
            square += residual * residual
        square /= n
        # A near miss at a held mean can straddle zero at low precision.
        # Keep an enclosure so the caller retries instead of declaring collapse.
        values[scale] = square.sqrt() if square > 0 else arb(0, square.abs_upper().sqrt())
    return "singleton", values, "normal fit on log odds" if odds else "normal fit on logs"
