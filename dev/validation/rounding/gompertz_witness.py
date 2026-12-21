"""Joint Gompertz certificates (#90). Only the proposal needs python-flint."""

import math
from fractions import Fraction as Q

from verifier import OVERFLOW, bits, cell


def exp_neg(t, precision):
    """Bound exp(-t) on a dyadic grid by alternating sums and squaring."""
    t = Q(t)
    if t < 0:
        raise ValueError("negative argument")
    if not t:
        return Q(1), Q(1)
    unit = 1 << precision
    if t >= precision:  # e > 2
        return Q(0), Q(1, unit)
    halvings = 0
    while t > Q(1, 2):
        t /= 2
        halvings += 1
    # Nonnegative term magnitudes decrease. Round each recursion outwards.
    lo = hi = lower_term = upper_term = unit
    k = 0
    while upper_term > 1:
        k += 1
        d = k*t.denominator
        lower_term = lower_term*t.numerator // d
        upper_term = -(-upper_term*t.numerator // d)
        if k % 2:
            lo -= upper_term
            hi -= lower_term
        else:
            lo += lower_term
            hi += upper_term
    # The first omitted term has opposite sign and magnitude <= one unit.
    if k % 2:
        hi += 1
    else:
        lo -= 1
    lo, hi = max(lo, 0), min(hi, unit)
    for _ in range(halvings):
        lo, hi = lo*lo // unit, -(-hi*hi // unit)
    return Q(lo, unit), Q(hi, unit)


def endpoint(x, b, precision):
    """Enclose the scaled score and profiled a at an exact positive b."""
    top, n = max(x), len(x)
    mean = sum(x)/n
    e, f = exp_neg(b*top, precision)
    # D = exp(-bM) sum(expm1(bx)), score numerator scaled by (bM)^2 exp(-bM).
    d_lo, d_hi = -n*f, -n*e
    s_lo, s_hi = (1+b*mean)*d_lo, (1+b*mean)*d_hi
    for v in x:
        l, h = exp_neg(b*(top-v), precision)
        d_lo += l
        d_hi += h
        c = 1+b*(mean-v)
        s_lo += c*(l if c >= 0 else h)
        s_hi += c*(h if c >= 0 else l)
    if d_lo <= 0:
        return None
    return s_lo, s_hi, n*b*e/d_hi, n*b*f/d_lo


def classify(x):
    if not x or any(not math.isfinite(v) or v < 0 for v in x):
        return "invalid_input"
    if min(x) == max(x):
        return "unbounded"
    data = list(map(Q, x))
    if 2*sum(data)**2 <= len(x)*sum(v*v for v in data):
        return "unattained"
    return "singleton"


def rounded(lo, hi):
    if lo >= OVERFLOW:
        return "out_of_range"
    v = float(lo)
    return bits(v) if cell(v).decide(lo, hi) == "certified" else None


def dyadic(pair):
    m, e = pair
    if (type(m) is not int or type(e) is not int or not 0 < m.bit_length() <= 4096
            or m <= 0 or abs(e) > 16384):
        raise ValueError("invalid endpoint")
    return m * Q(2)**e


def coefficients(sample, bracket, precision):
    left, right = bracket
    lo, hi = dyadic(left), dyadic(right)
    if lo >= hi or type(precision) is not int or not 32 <= precision <= 16384:
        return None
    x = list(map(Q, sample))
    l, h = endpoint(x, lo, precision), endpoint(x, hi, precision)
    if l is None or h is None or l[0] <= 0 or h[1] >= 0:
        return None
    # The profiled initial hazard is decreasing on the whole growth bracket.
    a, b = rounded(h[2], l[3]), rounded(lo, hi)
    return {"a": a, "b": b} if a and b else None


def replay(sample, record):
    """Bind the claim to external input words and recompute all conclusions."""
    try:
        x = list(map(float, sample))
        outcome = classify(x)
        expected = dict(family="gompertz", inputs=list(map(bits, x)), outcome=outcome)
        if outcome == "singleton":
            bounds, precision = record["b_bracket"], record["precision"]
            result = coefficients(x, bounds, precision)
            if result is None:
                return False
            expected.update(b_bracket=bounds, precision=precision, coefficients=result)
        return record == expected
    except (ValueError, TypeError, KeyError, OverflowError):
        return False


def certify(sample, precisions=(96, 192, 384, 768, 1536, 3072)):
    """Use Arb only to suggest a bracket. Return None on exhausted budget."""
    x = list(map(float, sample))
    record = dict(family="gompertz", inputs=list(map(bits, x)), outcome=classify(x))
    if record["outcome"] != "singleton":
        return record
    from flint import ctx
    from joint_profiles import gompertz

    for p in precisions:
        with ctx.workprec(p):
            _, targets, _ = gompertz(sorted(x))
            if targets is None:
                continue
            b = targets["b"]
            bounds = [list(map(int, v.man_exp())) for v in (b.lower(), b.upper())]
        z = dyadic(bounds[0])*Q(max(x))
        # Near the face the scaled numerator loses about three powers of z.
        # Large z can drive a to zero even when b is huge.
        loss = max(0, z.denominator.bit_length()-z.numerator.bit_length())
        precision = p + 64 + max(3*loss, 2200 if z > 64 else 0)
        result = coefficients(x, bounds, precision)
        if result:
            return dict(record, b_bracket=bounds, precision=precision, coefficients=result)
    return None
