"""Rigorous outer cover for all FKML global winners. See shape_cover.md."""
from fractions import Fraction as F
from math import isqrt
from itertools import combinations
from functools import lru_cache

S = 1 << 36  # coordinates and benchmark densities in units 1/S
M = 32       # shapes in units 1/M
U = 1 << 80  # lower or upper rounded increments and products


def benchmark(x, edge):
    """Lower bound on density times S at x/S for a fixed feasible law."""
    if edge:
        if not -S <= x < 2*S:
            raise ValueError("edge benchmark needs -1 <= x < 2")
        return S-1-isqrt(S**3//(3*S-x))
    if abs(x) >= 2*S:
        raise ValueError("benchmark needs |x| < 2")
    return isqrt((4*S*S-x*x)**2 // (16*(8*S*S-x*x)))


def rank_check(x, delta, edge, endpoint_factor=1):
    """Check the KL budget given a proved W*sqrt(f_min*f_max) upper bound."""
    if len(x) < 3 or not 0 < delta < 1 or not all(type(t) is int for t in x):
        raise ValueError("expected at least three integer ticks and 0 < delta < 1")
    m = len(x)-1
    span = x[-1]-x[0]
    # Lower bound on product of m times each probability spacing.
    # Use the outermost chord to absorb the remaining endpoint factors.
    factor = 1+2*delta**2
    p = U*benchmark(x[-1], edge)*span//(S*S)
    for a, b in zip(x, x[1:]):
        if a >= b:
            raise ValueError("expected distinct sorted observations")
        p = p*benchmark(a, edge)*(b-a)*m//(S*S)
        p = p*factor.numerator//factor.denominator
    return p >= U*endpoint_factor


@lru_cache(maxsize=4096)
def primitive(i, t, upper):
    """Outward bound on U * t^(i/M)/(i/M), i nonzero, 0<t<1."""
    assert i and 0 < t < 1 and type(t) is F
    # Floor U*t^(1/M) by repeated integer square roots.
    root = U**M*t.numerator//t.denominator
    for _ in range(M.bit_length()-1):
        root = isqrt(root)
    # The primitive increases with the root even for negative i.
    value = U*F(M, i)*F(root+int(upper), U)**i
    return -(-value//1) if upper else value//1


def increment(i, l, r, upper):
    # The integral of u^(a-1) decreases as a increases. At zero use
    # the adjacent nonzero exponent on the conservative side.
    if i == 0:
        i = -1 if upper else 1
    return primitive(i, r, upper)-primitive(i, l, not upper)


def cover(x, delta, anchors, edge=False):
    """Return closed grid cells containing all winners, or None on rank failure."""
    delta = F(delta)
    if not rank_check(x, delta, edge):
        return None
    return cells_from_ranks(x, delta, anchors)


def cells_from_ranks(x, delta, anchors):
    """Given a verified rank bound, cover shapes using exact sorted ticks."""
    anchors = sorted(set(anchors))
    if any(type(i) is not int or not 0 <= i < len(x) for i in anchors):
        raise ValueError("invalid anchor index")
    rank = [F(i, len(x)-1) for i in anchors]
    if any(not delta < t < 1-delta for t in rank):
        raise ValueError("anchors too close to endpoints")
    cells = {(i, j): (F(0), None) for i in range(-M, M) for j in range(-M, M)}
    for a, b in combinations(range(len(rank)), 2):
        l, r = rank[a], rank[b]
        if r-l <= 2*delta:
            continue
        gap = x[anchors[b]]-x[anchors[a]]
        bounds = []
        for left, right in ((l, r), (1-r, 1-l)):
            bounds.append({i: (increment(i+1, left+delta, right-delta, False),
                               increment(i, left-delta, right+delta, True))
                           for i in range(-M, M)})
        for (i, j), (lo, hi) in list(cells.items()):
            low, high = bounds[0][i], bounds[1][j]
            lower = max(lo, F((low[0]+high[0])*S, gap*U))
            upper = F((low[1]+high[1])*S, gap*U)
            if hi is not None:
                upper = min(hi, upper)
            if lower > upper:
                del cells[i, j]
            else:
                cells[i, j] = lower, upper  # common reciprocal scale
    return cells


def example(n=16384):
    """Dyadic approximations of symmetric half-shape quantiles."""
    return [2*(isqrt(S*S*i//n)-isqrt(S*S*(n-i)//n)) for i in range(1, n)]


def edge_example(n=16384):
    """Dyadic approximations of the left-contact quantiles."""
    return [S+S*i//n-2*isqrt(S*S*(n-i)//n) for i in range(1, n)]


if __name__ == "__main__":
    x = example()
    anchors = [i*512-1 for i in (1, 2, 4, 8, 12, 16, 20, 24, 28, 30, 31)]
    cells = cover(x, F(7, 512), anchors)
    assert cells and (16, 16) in cells
    lo = min(min(pair) for pair in cells)
    hi = max(max(pair) for pair in cells)+1
    print(f'{len(cells)} of {4*M*M} cells retained, each shape in [{lo}/{M}, {hi}/{M}]')
    assert (len(cells), lo, hi) == (144, 7, 25)
    for i in (15, 16):
        for j in (15, 16):
            lower, upper = cells[i, j]
            assert lower <= 1 <= upper
    assert cover(x, F(1, 512), anchors) is None

    y = edge_example()
    cells = cover(y, F(7, 512), anchors, edge=True)
    assert cells and all(cells[M-1, j][0] <= 1 <= cells[M-1, j][1] for j in (15, 16))
    bounds = [(min(p[i] for p in cells), max(p[i] for p in cells)+1) for i in range(2)]
    assert len(cells) == 96 and bounds == [(20, 32), (7, 21)]
    print(f'Edge benchmark retained {len(cells)} cells, bounds in 32nds {bounds}')
