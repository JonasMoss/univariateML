"""Joint Birnbaum–Saunders at held threshold, exact binary64 pilot (#90).

See the fatigue dossier for the sign argument. Replay uses only the sample,
the held threshold and the two proposed words. No accuracy assumption on
the proposal is needed.
"""
import math
from fractions import Fraction as Q

from verifier import OVERFLOW, cell, nearest_cut


def comparisons(sample, mu=0.0):
    """Return signs against nonnegative rational cuts in (alpha, beta) order."""
    xs = tuple(sample)
    if not xs or not math.isfinite(mu) or not all(map(math.isfinite, xs)):
        raise ValueError("require finite observations and threshold")
    t = [Q(x) - Q(mu) for x in xs]
    if min(t) <= 0:
        raise ValueError("threshold must be strictly below the sample")
    if min(t) == max(t):
        raise ValueError("unbounded likelihood on constant sample")
    n = len(t)
    a, h = sum(t)/n, n/sum(1/x for x in t)

    def scale(b):
        # Multiply by the positive reciprocal sum to clear the denominator.
        return ((b-h)**2 + h*(a-h))*sum(1/(x+b) for x in t) + n*(h-b)

    def shape(c):
        # Evaluate the conjugate product at m ± sqrt(d) in rational arithmetic.
        m = h*(2+c*c)/2
        d = m*m - a*h
        if d < 0:
            return 1
        p = v = Q(0)
        for x in t:
            den = x*x + 2*m*x + a*h
            p += (x+m)/den
            v += 1/den
        u = h*c*c*(m*p-d*v) + n*(h-m)
        w = h*c*c*(p-m*v) - n
        return u*u-d*w*w

    return shape, scale


def fit(sample, mu=0.0):
    """Return rounded alpha and beta. Positive infinity denotes overflow."""
    return tuple(nearest_cut(f, positive=True) for f in comparisons(sample, mu))


def replay(sample, mu, alpha, beta):
    """Check both supplied binary64 values without repeating the search."""
    for compare, value in zip(comparisons(sample, mu), (alpha, beta)):
        if math.isnan(value) or math.copysign(1, value) < 0:
            return False
        if math.isinf(value):
            if compare(OVERFLOW) < 0:
                return False
        else:
            c = cell(value)
            if not c.compare(compare(c.lower), compare(c.upper)):
                return False
    return True
