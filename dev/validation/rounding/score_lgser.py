"""Logarithmic-series MLE cut signs for positive counts with mean > 1."""
from flint import arb, fmpq


def comparator(sample):
    """Return the sign of theta_hat minus a rational cut, or None on overlap."""
    n, total = len(sample), sum(sample)

    def compare(cut):
        if cut <= 0:
            return 1
        if cut >= 1:
            return -1
        p, q = cut.numerator, cut.denominator
        # For c = p/q, the increasing mean is p/((q-p)*u), u = -log(1-c).
        # Form the smaller argument exactly before outward conversion to Arb.
        if 2*p <= q:
            u = -arb(fmpq(-p, q)).log1p()
        else:
            u = -arb(fmpq(q-p, q)).log()
        threshold = arb(fmpq(n*p, total*(q-p)))
        if u > threshold:
            return 1
        if u < threshold:
            return -1
        return None

    return compare
