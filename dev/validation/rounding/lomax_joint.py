"""Global Lomax comparison by exact score-derivative polynomial and Arb."""
from collections import Counter

from flint import arb, ctx, fmpq, fmpq_poly


def turning_points(levels, n):
    """Return all positive zeros of H', or None if isolation is unresolved."""
    r = fmpq_poly([0, 1])
    factors = [1 + r*fmpq(*x.as_integer_ratio()) for x in levels]
    d = fmpq_poly([1])
    for factor in factors:
        d *= factor
    # U = N/(n D), incorporating the integer frequency of each level.
    num = sum(c*(d//factor) for c, factor in zip(levels.values(), factors))
    p = ((n*d-num)*num**2 - n*n*r*d*(num*d.derivative()-num.derivative()*d)).numer()
    roots = p.complex_roots()
    if sum(mult for _, mult in roots) != p.degree():
        return None
    positive = []
    for root, _ in roots:
        if not root.imag.contains(0) or root.real < 0 or root.real.is_zero():
            continue
        if not root.imag.is_zero() or not root.real > 0:
            return None
        positive.append(root.real)
    positive.sort(key=lambda v: v.mid())
    if any(not a < b for a,b in zip(positive, positive[1:])):
        return None
    initial = next(c for c in p.coeffs() if c)
    return positive, (1 if initial > 0 else -1)


def isolate(score, lo, hi, direction):
    """Opposite signs around a unique crossing. Use geometric steps for wide spans."""
    for _ in range(ctx.prec+32):
        mid = ((lo*hi).sqrt() if hi > 4*lo else (lo+hi)/2).mid()
        if not lo < mid < hi:
            break
        value = direction*score(mid)
        if value > 0:
            lo = mid
        elif value < 0:
            hi = mid
        else:
            break
    return lo, hi


def interval(ball):
    """Replayable outward dyadic endpoints, including extremely large rates."""
    return [list(map(int, end.man_exp())) for end in (ball.lower(), ball.upper())]


def targets(family, sample, held):
    if sample[0] <= 0:
        return "invalid_input", {}, "expected positive observations"
    n = len(sample)
    levels = Counter(sample)
    result = turning_points(levels, n)
    if result is None:
        return "unresolved", None, "score derivative isolation"
    points, initial = result
    data = [(arb(x), c) for x,c in levels.items()]
    mean = sum(x*c for x,c in data)/n

    def average(r):
        return sum(c*(r*x).log1p() for x,c in data)/n

    def score(r):
        u = v = arb(0)
        for x,c in data:
            t = r*x
            u += c/(1+t)
            v += c*t/(1+t)
        return average(r)-v/u

    # H(0)=0. The first monotone interval contains no positive zero.
    # Past the final turning point H tends to minus infinity.
    # The lowest nonzero coefficient gives the first sign exactly.
    # Use the lower endpoint there, strictly before or at the first turn.
    signs = [initial] if points else []
    for point in points[1:]:
        value = score(point)
        if not (value > 0 or value < 0):
            return "unresolved", None, "score at a turning point"
        signs.append(1 if value > 0 else -1)
    probes = [v.lower() for v in points]
    if signs and signs[-1] > 0:
        tail = max(2*probes[-1], (4096/data[0][0]).upper())
        if not score(tail) < 0:
            return "unresolved", None, "tail sign"
        probes.append(tail)
        signs.append(-1)

    detail = dict(turning_points=len(points), stationary=[], winner=None)
    candidates = [(arb(0), "exponential", {})]
    for i, (left, right) in enumerate(zip(signs, signs[1:])):
        if left == right:
            continue
        lo, hi = isolate(score, probes[i], probes[i+1], left)
        entry = dict(kind="peak" if left > 0 else "valley",
                     rate=[list(map(int, v.man_exp())) for v in (lo, hi)])
        detail["stationary"].append(entry)
        if left > 0:
            rate = lo.union(hi)
            if not rate > 0:
                return "unresolved", None, "peak bracket too wide"
            a = average(rate)
            gap = (rate*mean/a).log()-a
            if not gap.is_finite():
                return "unresolved", None, "profile height"
            entry["gain"] = interval(gap)
            candidates.append((gap, len(detail["stationary"])-1,
                               {"lambda": rate, "kappa": 1/a}))

    for gap, index, params in candidates:
        if all(gap > other for other,j,_ in candidates if j != index):
            detail["winner"] = index
            return ("singleton" if params else "unattained"), params, detail
    return "unresolved", None, detail
