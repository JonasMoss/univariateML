"""Arb cut comparison for the infinite-support zeta MLE."""
from collections import Counter

from flint import arb, arb_series, ctx


def comparator(sample):
    """Validated positive integer data with at least one observation above one."""
    n = len(sample)
    counts = Counter(sample)
    counts.pop(1, None)
    log_sums = {}

    def compare(cut):
        """Sign of fitted s minus rational cut, or None on interval overlap."""
        if cut <= 1:
            return 1
        # For s >= 4, E_s log X <= sum_{k>=2} k^(1-s) <= 2^(2-s).
        # At this guard that is below 1/(2n), hence below the sample mean.
        if cut >= n.bit_length() + 3:
            return -1

        s = arb(cut.numerator) / arb(cut.denominator)
        if not s > 1:
            return None
        z = arb_series([s, 1], 2).zeta()
        if z.prec < 2:
            return None
        if ctx.prec not in log_sums:
            log_sums[ctx.prec] = sum((weight * arb(x).log() for x, weight in counts.items()),
                                     arb(0))
        # The strictly decreasing score has the same sign as this expression.
        score = -n * z[1] - z[0] * log_sums[ctx.prec]
        if score > 0:
            return 1
        if score < 0:
            return -1
        return 0 if score.is_zero() else None

    return compare
