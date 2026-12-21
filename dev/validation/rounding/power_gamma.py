"""Conditional transformed gamma fits with a held binary64 power."""
import math
from fractions import Fraction as Q

from flint import arb

from transformed_gamma import _ball, _profile_sign, _sign


def _log_ratio(v, base):
    """Log of a positive rational ratio, retaining exact small differences."""
    if v < base:
        return -_log_ratio(base, v)
    return _ball((v-base)/base).log1p()


def _log_moment(t):
    # A normalized exponent is zero, so the sum is >= 1. For tiny powers
    # keep the increments from 1 until after averaging.
    if all(z > -1 for z in t):
        return (sum(z.expm1() for z in t)/len(t)).log1p()
    return (sum(z.exp() for z in t)/len(t)).log()


def _integer_scale(x, p, shape):
    """Compare a power root with positive cuts using exact arithmetic."""
    moment = sum(v**p for v in x)/(len(x)*shape)
    if abs(p) == 1:
        return moment**p

    def compare(cut):
        delta = p*(moment-cut**p)
        return (delta > 0) - (delta < 0)

    return compare


def targets(family, sample, held):
    """Build public shape1 and scale targets for fixed shape2."""
    if family not in ("trgamma", "invtrgamma"):
        raise ValueError("unknown transformed gamma family")
    if set(held) not in ({"shape2"}, {"shape1", "shape2"}, {"shape2", "scale"}):
        raise ValueError("hold shape2 and leave at least one other parameter free")
    if not sample or not all(v > 0 and math.isfinite(v) for v in sample):
        return "invalid_input", {}, "expected finite positive observations"
    if len(held) == 1 and sample[0] == sample[-1]:
        return "unbounded", {}, "constant data allow shape1 to diverge"

    direction = 1 if family == "trgamma" else -1
    p = direction*held["shape2"]
    x = list(map(Q, sample))
    if "scale" in held:
        scale = Q(held["scale"])
        level = arb(p)*sum(_log_ratio(v, scale) for v in x)/len(x)

        def held_scale_shape(cut):
            return _sign(level-_ball(cut).digamma())

        return "singleton", {"shape1": held_scale_shape}, "held-scale digamma score"
    if "shape1" in held and abs(p) <= 16 and p == int(p):
        scale = _integer_scale(x, int(p), Q(held["shape1"]))
        return "singleton", {"scale": scale}, "integer power comparison"

    anchor = x[-1] if direction > 0 else x[0]
    t = [arb(p)*_log_ratio(v, anchor) for v in x]
    log_moment = _log_moment(t)

    def log_shape(cut):
        return log_moment + arb(p)*_log_ratio(anchor, cut)

    if "shape1" in held:
        log_fixed = arb(held["shape1"]).log()

        def held_shape_scale(cut):
            return _sign(direction*(log_shape(cut)-log_fixed))

        return "singleton", {"scale": held_shape_scale}, "normalized power mean"

    gap = log_moment - sum(t)/len(t)
    if not gap > 0:
        return "singleton", None, "retry unresolved positive Jensen gap"

    def compare_shape(cut):
        return _profile_sign(_ball(cut), gap)

    # 1/(2a) < log(a)-psi(a) < 1/a. The upper bound follows from
    # psi(a+1) > integral_a^(a+1) psi(t) dt = log(a).
    lo, hi = -(2*gap).log(), -gap.log()

    def compare_scale(cut):
        z = log_shape(cut)
        if z < lo:
            return -direction
        if z > hi:
            return direction
        # Only exponentiate a log shape close to the root.
        if not z.is_finite() or not abs(z) < 4096:
            return None
        sign = _profile_sign(z.exp(), gap)
        return None if sign is None else -direction*sign

    return ("singleton", {"shape1": compare_shape, "scale": compare_scale},
            "normalized power gamma profile")
