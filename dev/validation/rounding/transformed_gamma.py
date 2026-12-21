"""Public-coordinate cut comparisons for gamma and three transformed families."""
import math
from fractions import Fraction as Q

from flint import arb, fmpq

from exact_reciprocals import _reciprocal_sum


_NAMES = {
    "gamma": ("shape", "scale"),
    "invgamma": ("alpha", "beta"),
    "lgamma": ("shapelog", "ratelog"),
    "naka": ("shape", "scale"),
}


def _ball(q):
    return arb(fmpq(q.numerator, q.denominator))


def _sign(x):
    if x > 0:
        return 1
    if x < 0:
        return -1
    return 0 if x.is_zero() else None


def _profile_sign(a, gap):
    """Compare the fitted shape to a using a decreasing score."""
    if a > 0:
        # Binet's integral for log(a)-psi(a) has a positive remainder
        # after 1/(2a), bounded above by 1/(12a^2).
        leading = 1 / (2*a)
        if leading > gap:
            return 1
        if leading + leading*leading/3 < gap:
            return -1
        return _sign(a.log() - a.digamma() - gap)
    return None


def _deviance(y, center):
    # Keep the small increment when y nearly equals the center. Use the
    # original ratio away from one, where subtraction may erase tiny y.
    u = (y-center)/center
    if abs(u) < .5:
        return u - u.log1p()
    return u - (y/center).log()


def targets(family, sample, held):
    """Build free targets at the caller's current Arb precision.

    The caller supplies sorted binary64 observations and checks positive
    finite held values. Rebuild the targets when increasing precision.
    """
    shape, other = _NAMES[family]
    if held and set(held) not in ({shape}, {other}):
        raise ValueError("expected at least one free gamma-family parameter")
    lower = 1 if family == "lgamma" else 0
    if not sample or not all(math.isfinite(x) and x > lower for x in sample):
        return "invalid_input", {}, f"expected finite observations above {lower}"
    if not held and sample[0] == sample[-1]:
        return "unbounded", {}, "constant data allow shape to diverge"

    n = len(sample)
    if family == "gamma":
        mean = sum(map(Q, sample))/n
        y = [arb(x) for x in sample]
    elif family == "invgamma":
        mean = _reciprocal_sum(sample, 0, n)/n
        y = [1/arb(x) for x in sample]
    elif family == "naka":
        squares = [Q(x)**2 for x in sample]
        mean = sum(squares)/n
        y = [_ball(v) for v in squares]
    else:
        y = [arb(x).log() for x in sample]
        mean = sum(y)/n

    if shape in held:
        if family == "gamma":
            result = mean/Q(held[shape])
        elif family == "naka":
            result = mean
        elif family == "invgamma":
            result = Q(held[shape])/mean
        else:
            result = arb(held[shape])/mean
        return "singleton", {other: result}, "closed form at held shape"

    if other in held and family != "naka":
        log_rate = arb(held[other]).log()
        level = sum(v.log() for v in y)/n + (-log_rate if family == "gamma" else log_rate)

        def compare_shape(cut):
            return _sign(level - _ball(cut).digamma())

        return "singleton", {shape: compare_shape}, "strictly increasing digamma"

    center = mean if family == "lgamma" else _ball(mean)
    if other in held:
        # Nakagami scale is the gamma mean, so fixing it also changes
        # the rate when the shape moves.
        if sample[0] == sample[-1] and mean == Q(held[other]):
            return "unbounded", {}, "all squared observations equal the held scale"
        center = arb(held[other])
    gap = sum(_deviance(v, center) for v in y)/n

    def compare_shape(cut):
        return _profile_sign(_ball(cut), gap)

    values = {shape: compare_shape}
    if other not in held:
        if family == "naka":
            values[other] = mean
        elif family == "gamma":
            def compare_scale(cut):
                direction = _profile_sign(center/_ball(cut), gap)
                return None if direction is None else -direction

            values[other] = compare_scale
        else:
            values[other] = lambda cut: _profile_sign(center*_ball(cut), gap)
    return "singleton", values, "strictly decreasing log shape minus digamma"
