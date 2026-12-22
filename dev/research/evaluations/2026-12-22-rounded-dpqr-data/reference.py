"""Independent mpmath reference for the correctly rounded exp, weibull and logis d/p/q.

reference(call) returns the nearest-even double, computed at 1300 bits (390
digits). A value too close to a rounding midpoint is recomputed at 6000 bits
(1800 digits). What still coincides is taken to be an exact tie, moved to the
side of a term e^-|z|, |z| > 5000, when the formula left one out.
"""
import math
import struct
from mpmath import mp, mpf

EXP, WEIBULL, LOGIS = 0, 1, 2
D, P, Q = 0, 4, 8
LOWER, LOG = 16, 32
INF = math.inf
FAR = 5000


def nearest_even(man, exp, side):
    """Nearest-even double of man*2^exp plus an infinitesimal of sign `side`.
    Also the distance to the nearest midpoint as a Fraction-free pair."""
    sign = -1 if man < 0 else 1
    man, side = abs(man), side * sign
    if man == 0:
        return (-0.0 if side * sign < 0 else 0.0)
    top = man.bit_length() - 1 + exp
    if top >= 1024:
        return sign * INF
    unit = max(top - 52, -1074)
    drop = unit - exp
    if drop <= 0:
        n = man << -drop
    else:
        n, rest = man >> drop, man & ((1 << drop) - 1)
        half = 1 << (drop - 1)
        if rest > half or (rest == half and (side > 0 or (side == 0 and n & 1))):
            n += 1
    try:
        return sign * math.ldexp(n, unit)
    except OverflowError:
        return sign * INF


def gap(v):
    """Distance of v to the nearest rounding midpoint, exactly up to mp.prec."""
    if v == 0:
        return mpf(0)
    e = max(mp.mag(v) - 53, -1074)
    t = mp.ldexp(abs(v), -e)
    n = mp.floor(t)
    best = abs(t - n - mpf(1) / 2)
    if n == 2**52:  # the smaller spacing below a power of two
        best = min(best, abs(t - n + mpf(1) / 4))
    return mp.ldexp(best, e)


# Each formula returns (value, size of its largest term, side of an omitted term).
def tail(h, lower, log):
    if h > 2**22:
        if lower:
            return (mpf(0), mpf(1), -1) if log else (mpf(1), mpf(1), -1)
        return (-h, h, 0) if log else (mpf(0), mpf(1), 1)
    if not lower:
        return (-h, h, 0) if log else (mp.exp(-h),) * 2 + (0,)
    v = -mp.expm1(-h)
    if log:
        v = mp.log(v) if h < 1 else mp.log1p(-mp.exp(-h))
    return v, abs(v), 0


def hazard(p, lower, log):
    p = mpf(p)
    if log:
        if not lower:
            return -p
        return -mp.log1p(-mp.exp(p)) if p < -1 else -mp.log(-mp.expm1(p))
    return -mp.log1p(-p) if lower else -mp.log(p)


def boundary(function, x, lower, log, support):
    """d/p/q at the ends of the support or of the probability range."""
    if function == Q:
        low, high = (-INF, 0.0) if log else (0.0, 1.0)
        if x == low or x == high:
            return support if (x == low) == lower else INF
        return None
    if function == D:
        return (-INF if log else 0.0) if (x < max(support, -1e999) or math.isinf(x)) else None
    if x <= support or x == INF:
        full = (x == INF) == lower
        return (0.0 if log else 1.0) if full else (-INF if log else 0.0)
    return None


def formula(code, x, a, b):
    family, function, lower, log = code & 3, code & 12, bool(code & LOWER), bool(code & LOG)
    X = mpf(x)
    if family == EXP:
        r = mpf(a)
        if function == Q:
            v = hazard(x, lower, log) / r if not (log and lower and x < -2**22) else mpf(0)
            return v, v, 1 if v == 0 else 0
        h = r * X
        if function == P:
            return tail(h, lower, log)
        if log:
            return mp.log(r) - h, max(abs(mp.log(r)), h), 0
        if h > 2**22:
            return mpf(0), mpf(1), 1
        v = r * mp.exp(-h)
        return v, v, 0
    if family == WEIBULL:
        k, s = mpf(a), mpf(b)
        if function == Q:
            if log and lower and x < -2**22:
                logh, side = X, 1
            else:
                logh = mp.log(hazard(x, lower, log))
            t = logh / k
            if abs(t) > 2**22:
                return (mpf(0), mpf(1), 1) if t < 0 else (mp.ldexp(1, 3000), mpf(1), 0)
            v = s * mp.exp(t)
            return v, v, 0
        t = k * mp.log(X / s)
        if function == P:
            if abs(t) > 2**22:
                if t > 0:
                    return tail(mp.ldexp(1, 5000), lower, log)
                if log:
                    return (t, -t, 0) if lower else (mpf(0), mpf(1), -1)
                return (mpf(0), mpf(1), 1) if lower else (mpf(1), mpf(1), -1)
            return tail(mp.exp(t), lower, log)
        if t > 2**22:
            return (-mp.ldexp(1, 5000), mpf(1), 0) if log else (mpf(0), mpf(1), 1)
        h = mp.exp(t) if t > -2**22 else mpf(0)
        c = mp.log(k / X)
        if log:
            return c + t - h, max(abs(c), abs(t), h), 0
        if h > 2**22:
            return mpf(0), mpf(1), 1
        v = k / X * h * mp.exp(-h)
        return (v, v, 0) if h else (mpf(0), mpf(1), 1)
    m, s = mpf(a), mpf(b)
    if function == Q:
        sign = 1 if lower else -1
        if log:
            if x < -FAR:
                return m + sign * s * X, abs(m) + abs(s * X), sign
            logit = X - (mp.log(-mp.expm1(X)) if x > -1 else mp.log1p(-mp.exp(X)))
        else:
            logit = mp.log(X / (1 - X))
        return m + sign * s * logit, abs(m) + abs(s * logit), 0
    z = (X - m) / s
    w = abs(z)
    if function == P:
        small = (z <= 0) == lower
        if w > FAR:
            if small:
                return (-w, w, -1) if log else (mpf(0), mpf(1), 1)
            return (mpf(0), mpf(1), -1) if log else (mpf(1), mpf(1), -1)
        e = mp.exp(-w)
        if log:
            v = -mp.log1p(e) - (w if small else 0)
        else:
            v = (e if small else 1) / (1 + e)
        return v, abs(v), 0
    if w > FAR:
        if not log:
            return mpf(0), mpf(1), 1
        return -w - mp.log(s), w + abs(mp.log(s)), -1
    e = mp.exp(-w)
    if not log:
        v = e / (s * (1 + e)**2)
        return v, v, 0
    # -log(4s)-2 log cosh(w/2)
    c = 2 * mp.log1p(2 * mp.sinh(w / 4)**2)
    f = mp.log(4 * s)
    return -f - c, max(abs(f), c), 0


class Hard:
    """What the reference had to decide beyond 390 digits."""
    refined = 0
    ties = 0
    closeness = None  # log2 of the last distance to a midpoint, in ulps; None for a tie


def reference(call):
    code, x, a, b = call
    family, function = code & 3, code & 12
    lower, log = bool(code & LOWER), bool(code & LOG)
    Hard.closeness = None
    end = boundary(function, x, lower, log, -INF if family == LOGIS else 0.0)
    if end is not None:
        return end
    if family == WEIBULL and function == D and x == 0 and a != 1:
        return INF if a < 1 else (-INF if log else 0.0)
    if family == WEIBULL and function == D and x == 0:  # shape one: an exponential
        mp.prec = 1300
        v = -mp.log(mpf(b)) if log else 1 / mpf(b)
        return nearest_even(*parts(v), 0)
    for prec in (1300, 6000):
        mp.prec = prec
        v, size, side = formula(*call)
        near = gap(v)
        Hard.closeness = int(mp.mag(near)) - max(int(mp.mag(v)) - 53, -1074) if v and near else None
        # Relative errors of a few operations, amplified at most 2^80 by a
        # quotient near one or by an exponent below 2^23.
        if v and near > mp.ldexp(size, 120 - prec):
            return nearest_even(*parts(v), side)
        if not v and side:
            return nearest_even(0, 0, side)
        if prec == 1300:
            Hard.refined += 1
    Hard.ties += 1
    Hard.closeness = None
    # Snap to the midpoint it cannot be told apart from.
    mp.prec = 1000
    v = +v if abs(v) > mp.ldexp(size, 200 - 6000) else mpf(0)
    return nearest_even(*parts(v), side)


def parts(v):
    sign, man, exp, _ = v._mpf_
    return (-int(man) if sign else int(man)), int(exp)


def bits(v):
    return struct.unpack('<q', struct.pack('<d', v))[0]
