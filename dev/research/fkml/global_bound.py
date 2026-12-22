"""Exact upper bounds on sup L / L(span uniform). See global_uniform.md."""
from fractions import Fraction as F
from math import prod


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


def log_supremum(x):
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
    if len(set(y)) == n:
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
    with localcontext() as ctx:
        ctx.prec = 40
        # Decimal.ln is correctly rounded to nearest. Enclose it first.
        ctx.rounding = ROUND_FLOOR
        lower = n*(Decimal(unit).ln().next_minus()-Decimal(span).ln().next_plus())
        ctx.rounding = ROUND_CEILING
        upper = (n*Decimal(unit).ln().next_plus()-Decimal(mantissa).ln().next_minus()
                 + (-exponent)*Decimal(2).ln().next_minus())
        return nextafter(float(lower), -inf), nextafter(float(upper), inf)
