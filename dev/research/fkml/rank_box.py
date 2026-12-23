"""Enclose all free FKML maximizers for arbitrary distinct binary64 samples.

See shape_cover.md for the spacing bound and interior.md for refinement.
A failed sufficient test returns None, with no exclusion claim.
"""
from fractions import Fraction as F
from math import inf, isfinite, isqrt, nextafter

from endpoint_cover import Q, refine
from shape_cover import M, S, benchmark, cells_from_ranks
from block_bound import rank_product

U = 1 << 256


def witness_product(x, edge, *, spacings=False, cuts=None):
    """Scaled lower product in tick units, optionally including chord factors."""
    # Map the observed range onto a rational subinterval of the support.
    # Approximate the outer quantiles, allowing exact left contact on the edge.
    n = len(x)
    right = 2*S - 2*isqrt(S*S//(n+1)) - S//(n+1)
    left = -S if edge else -right
    width = right-left
    span = x[-1]-x[0]
    # For adjacent spacings B = W*f_last * product((n-1)*gap_i*f_i). Keep the original
    # spacings exact. Only density evaluation rounds to the benchmark grid,
    # always towards lower density (larger |y| or larger y on the edge).
    mantissa, exponent = U*width*benchmark(right, edge)//(S*S), 0
    if not spacings or cuts is not None:
        mantissa, exponent = rank_product(x, set(cuts)) if spacings else (1, 0)
        mantissa *= U*width*benchmark(right, edge)
        mantissa = (mantissa << span.bit_length())//(span*S*S)
        exponent -= span.bit_length()
    denom = span*S*S
    for a, b in zip(x, x[1:]):
        y = span*left + (a-x[0])*width
        tick = -(-(y if edge else abs(y))//span)
        density = benchmark(tick, edge)
        # Renormalize down after multiplication, so an early run of large
        # spacings cannot grow an unbounded integer mantissa.
        value = mantissa*width*density
        if spacings and cuts is None:
            value *= (b-a)*(n-1)
        shift = value.bit_length()-denom.bit_length()-(U.bit_length()-1)
        mantissa = (value << max(0, -shift))//(denom << max(0, shift))
        exponent += shift
    return mantissa, exponent-(U.bit_length()-1)


def spacing_bound(x, edge, cuts=None):
    """Lower bound U * B using an affine image of a benchmark law."""
    mantissa, exponent = witness_product(x, edge, spacings=True, cuts=cuts)
    exponent += U.bit_length()-1
    return (mantissa << exponent) if exponent >= 0 else (mantissa >> -exponent)


def rank_radius(bound, m, factor=F(1)):
    """Find a passing dyadic delta by bounding (1+2*delta**2)^(-m) up."""
    def passes(k):
        base = -(-U*2048**2//(2048**2+2*k*k))
        p, count = U, m
        while count:
            if count & 1:
                p = -(-p*base//U)
            count >>= 1
            base = -(-base*base//U)
        return bound >= factor*p

    lo, hi = 0, 32
    if not passes(hi):
        return None
    while hi-lo > 1:
        mid = (lo+hi)//2
        if passes(mid):
            hi = mid
        else:
            lo = mid
    return F(hi, 2048)


def orientation(ticks):
    n = len(ticks)
    skew = ticks[-1]+ticks[0]-ticks[n//2]-ticks[(n-1)//2]
    edge = abs(skew)*20 > ticks[-1]-ticks[0]
    return edge, edge and skew < 0


def outer(x):
    """Return (contact possible, reflected, bounds on l,r,A,B) or None."""
    n = len(x)
    if n < 64 or not all(map(isfinite, x)) or any(a >= b for a, b in zip(x, x[1:])):
        return None
    ratios = [v.as_integer_ratio() for v in x]
    unit = max(d for _, d in ratios)
    ticks = [a*(unit//d) for a, d in ratios]
    # Choose orientation and benchmark heuristically. Neither decision
    # constrains the fitted model or assumes any symmetry of the sample.
    edge, flip = orientation(ticks)
    if flip:
        ticks = [-a for a in reversed(ticks)]
    bound = spacing_bound(ticks, edge)
    delta = rank_radius(bound, n-1)
    anchors = [i*(n+1)//32-1 for i in (1, 2, 4, 8, 12, 16, 20, 24, 28, 30, 31)]
    indices = [0] + [max(1, (n+1)//i-1) for i in (2, 8, 4, 32, 128, 512, 16)]
    if delta is None:
        # KL controls cumulative mass only at boundaries of verified blocks.
        cuts = anchors + indices + [n-1-i for i in indices]
        bound = spacing_bound(ticks, edge, cuts)
        delta = rank_radius(bound, n-1)
        if delta is None:
            return None
    if F(anchors[0], n-1) <= delta or F(anchors[-1], n-1) >= 1-delta:
        return None
    cells = cells_from_ranks(ticks, delta, anchors)
    if not cells or min(map(min, cells)) <= 0:
        return None
    m = M
    while m < (1024 if edge else 2048):
        if len(cells) > 20000:
            return None
        if m >= 512 and not edge:
            low = min(map(min, cells))
            high = max(map(max, cells))+1
            if high < m:
                # W sqrt(f_min f_max) <= (2m/low) delta^(2(1-high/m)).
                # Round up using integer powers, then tighten the rank test.
                target = delta**(2*(m-high))
                lo, hi = 0, 1024  # 1 is always valid by the chord inequality
                while hi-lo > 1:
                    mid = (lo+hi)//2
                    if F(mid*low, 2048*m)**m >= target:
                        hi = mid
                    else:
                        lo = mid
                delta = rank_radius(bound, n-1, F(hi, 1024))
        m *= 2
        cells = refine(ticks, cells, delta, m, indices)
        if not cells:
            return None

    def limits(k):
        lo = min(key[k] for key in cells)
        hi = max(key[k] for key in cells)+1
        return max(val[2*k+1] for val in cells.values()), F(m, hi), F(m, lo)

    l, a, A = limits(0)
    r, b, B = limits(1)
    if edge:
        if A > F(11, 10) or l*100000 > 73*Q or r*20 > Q:
            return None
    elif a < F(37, 20) or A > F(11, 5) or max(l, r)*25 > Q:
        return None
    if b < F(37, 20) or B > F(11, 5):
        return None
    bounds = [(0, nextafter(h/Q, inf)) for h in (l, r)]
    bounds += [(max(1., nextafter(lo, -inf)), nextafter(hi, inf))
               for lo, hi in ((a, A), (b, B))]
    return edge, flip, bounds
