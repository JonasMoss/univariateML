"""Certified chord bounds on adaptive blocks of distinct integer ticks."""
from math import exp, fsum

Q = 1 << 56


def proposal(x, i, j):
    """Float heuristics only. Suggest a split or the tilt for exact checks."""
    m = j-i
    span = x[j]-x[i]
    t = [(v-x[i])/span for v in x[i+1:j]]
    log_c = 0.
    for _ in range(12):
        c = exp(log_c)
        y = [c*v/((1-v)+c*v) for v in t]
        error = fsum(y)-(m-1)/2
        if abs(error) <= m*1e-14:
            break
        slope = fsum(v*(1-v) for v in y)
        if not slope or abs(error) > 12*slope:
            return (i+j)//2, None
        log_c -= max(-2., min(2., error/slope))
    worst, prefix, split = 0., 0., None
    for k, v in enumerate(y, 1):
        deficit = m*v*v-(2*k-1)*v+2*prefix
        if deficit > worst:
            worst, split = deficit, i+k
        prefix += v
    return split, c


def verify(x, i, j, c):
    """Bracket the exact centering tilt and check every interior put."""
    a, d = c.as_integer_ratio()
    lo, hi, d = a*(Q-(1 << 24)), a*(Q+(1 << 24)), d*Q
    left = right = 0
    m = j-i
    for k, v in enumerate(x[i+1:j], 1):
        u, w = v-x[i], (x[j]-v)*d
        low = Q*u*lo//(w+u*lo)
        high = Q*u*hi//(w+u*hi)
        # right+k-1 encloses the preceding sum from above, in Q ticks.
        if ((2*k-1)*low-2*(right+k-1))*Q < m*(high+1)**2:
            return None
        left += low+1
        right += high
    if 2*left <= (m-1)*Q <= 2*right:
        return lo, hi, d
    return None


def blocks(x, cuts):
    pending = [(i, j, 0) for i, j in zip(cuts, cuts[1:])]
    while pending:
        i, j, depth = pending.pop()
        if j-i == 1 or depth >= 48:
            for k in range(i, j):
                yield k, k+1, (1, 1, 1)
            continue
        split, c = proposal(x, i, j)
        if split is None:
            tilt = verify(x, i, j, c)
            if tilt:
                yield i, j, tilt
                continue
            split = (i+j)//2
        pending.extend([(i, split, depth+1), (split, j, depth+1)])


def product(x, cuts=()):
    """Return (mantissa, exponent) rounding 1/sup L down in tick units.

    Preserve all requested ranks as block boundaries for KL inference.
    Caller supplies strictly increasing ticks.
    """
    n = len(x)
    points = sorted({0, n-1, *cuts})
    return factors(x, blocks(x, points), x[-1]-x[0])


def factors(x, partition, initial=1):
    n = len(x)
    mantissa, exponent = initial, 0
    for i, j, (lo, hi, d) in partition:
        span = x[j]-x[i]
        num, den = (n-1)*span, j-i
        for k in range(i, j):
            # The two half-weight endpoint derivatives cancel exactly.
            if k == i:
                value, divisor = mantissa*num, den
            else:
                z = (x[j]-x[k])*d+(x[k]-x[i])*lo
                value = mantissa*num*z*z
                divisor = den*hi*d*span*span
            shift = value.bit_length()-divisor.bit_length()-128
            mantissa = (value << max(0, -shift))//(divisor << max(0, shift))
            exponent += shift
    return mantissa, exponent


def rank_product(x, cuts):
    """One partition per queried rank. Share all unaffected block factors."""
    mantissa, exponent = x[-1]-x[0], 0
    unit = 1 << 128
    worst = unit
    for block in blocks(x, [0, len(x)-1]):
        i, j, _ = block
        a, e = factors(x, [block])
        mantissa *= a
        shift = mantissa.bit_length()-128
        mantissa >>= shift
        exponent += e+shift
        for cut in cuts:
            if i < cut < j:
                b, f = factors(x, blocks(x, [i, cut, j]))
                # Cancel the very same rounded factor a*2**e used above.
                if f <= e+1:
                    worst = min(worst, ((2*unit*b)//a) >> (e+1-f))
    return mantissa*worst, exponent-128
