"""Exact upper bounds on sup L / L(span uniform). See global_uniform.md."""
from fractions import Fraction as F
from math import prod

from block_bound import product
from rank_box import orientation, witness_product


def ratio_bound(x):
    """Use the adjacent chords for distinct data. Return a rational."""
    y = sorted(map(F, x))
    if len(y) < 2 or len(set(y)) != len(y):
        raise ValueError("Need at least two distinct observations without ties")
    step = (y[-1]-y[0])/(len(y)-1)
    return prod(step/(b-a) for a, b in zip(y, y[1:]))


def paired_bound_squared(x):
    """Bound the squared ratio even with ties up to half the sample."""
    y = sorted(map(F, x))
    k = len(y)//2
    if k == 0 or any(a == b for a, b in zip(y, y[k:])):
        raise ValueError("Need a nonempty sample without strict majority ties")
    return prod(((y[-1]-y[0])/abs(a-b))**2 for a, b in zip(y, y[k:]+y[:k]))


def logistic_product(y):
    """Lower bound on the likelihood in ticks for a feasible logistic fit."""
    n = len(y)
    center = y[n//2]
    # Use 5/11 as a rational approximation to 1/(2 log 3).
    scale = 5*(y[3*n//4]-y[n//4])
    if not scale:
        return None
    mantissa, exponent = 1, 0
    q = 1 << 96
    for v in y:
        # exp(-z) >= (1-z/2**24)**(2**24), with a nonnegative base.
        t = q-((11*abs(v-center)*(q >> 24)+scale-1)//scale)
        if t <= 0:
            return None
        for _ in range(24):
            t = t*t >> 96
        if not t:
            return None
        value = mantissa*11*t*q
        divisor = scale*(q+t)**2
        shift = value.bit_length()-divisor.bit_length()-128
        mantissa = (value << max(0, -shift))//(divisor << max(0, shift))
        exponent += shift
    return mantissa, exponent


def log_supremum(x, *, grouped=True, witnesses=True):
    """Outward bounds on sup log L for finite binary64 data, including ties."""
    from decimal import Decimal, localcontext, ROUND_FLOOR, ROUND_CEILING
    from math import inf, nextafter

    ratios = [v.as_integer_ratio() for v in sorted(x)]
    n = len(ratios)
    if n < 2:
        return None
    unit = max(d for _, d in ratios)
    y = [a*(unit//d) for a, d in ratios]
    span = y[-1]-y[0]
    distinct = len(set(y)) == n
    if distinct:
        mantissa = span
        factors = ((n-1)*(b-a) for a, b in zip(y, y[1:]))
    else:
        mantissa = 1
        factors = (abs(a-y[(i+n//2) % n]) for i, a in enumerate(y))
    # 1/L >= product / unit**n. Keep the leading 128 bits downwards.
    exponent = 0
    for factor in factors:
        if factor == 0:  # strict majority
            return None
        mantissa *= factor
        shift = max(0, mantissa.bit_length()-128)
        mantissa >>= shift
        exponent += shift
    if grouped and distinct and n >= 3:
        alt, power = product(y)
        # Compare normalized products without a potentially enormous shift.
        diff = alt.bit_length()+power-mantissa.bit_length()-exponent
        if diff > 0 or (diff == 0 and
                        alt << mantissa.bit_length() > mantissa << alt.bit_length()):
            mantissa, exponent = alt, power
    with localcontext() as ctx:
        ctx.prec = 40
        # Decimal.ln is correctly rounded to nearest. Enclose it first.
        ctx.rounding = ROUND_FLOOR
        lower = n*(Decimal(unit).ln().next_minus()-Decimal(span).ln().next_plus())
        candidates = []
        if witnesses:
            edge, flip = orientation(y)
            oriented = [-v for v in reversed(y)] if flip else y
            candidates.append(witness_product(oriented, edge))
            logistic = logistic_product(y)
            if logistic:
                candidates.append(logistic)
        for a, k in candidates:
            log2 = Decimal(2).ln()
            log2 = log2.next_minus() if k >= 0 else log2.next_plus()
            lower = max(lower, n*Decimal(unit).ln().next_minus()
                        + Decimal(a).ln().next_minus() + k*log2)
        ctx.rounding = ROUND_CEILING
        log2 = Decimal(2).ln()
        log2 = log2.next_minus() if exponent >= 0 else log2.next_plus()
        upper = (n*Decimal(unit).ln().next_plus()-Decimal(mantissa).ln().next_minus()
                 + (-exponent)*log2)
        return nextafter(float(lower), -inf), nextafter(float(upper), inf)
