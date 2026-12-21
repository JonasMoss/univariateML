"""Research oracle for free pairs. Requires python-flint 0.9.0."""
from fractions import Fraction
from math import isfinite
from struct import pack

from flint import arb, ctx


def nearest(endpoint):
    # Arb gives an exact dyadic endpoint. CPython rounds Fraction to nearest-even.
    m, e = map(int, endpoint.man_exp())
    try:
        return float(Fraction(m) * Fraction(2)**e)
    except OverflowError:
        return None


def rounded(ball):
    a, b = nearest(ball.lower()), nearest(ball.upper())
    if a is not None and b is not None and pack('>d', a) == pack('>d', b):
        return a
    return None


def attempt(x, family, mu):
    y = [arb(v) for v in x]
    if family == 'gumbel':
        y = [-v for v in y]
    else:
        y = [(v - arb(mu)).log() for v in y]
        if family != 'weibull':
            y = [-v for v in y]
    peak, bottom = (y[-1], y[0]) if family == 'weibull' else (y[0], y[-1])
    width = peak - bottom
    if not width > 0:
        return None
    d = [(peak - v) / width for v in y]
    n = len(x)
    mean = sum(d) / n

    def evaluate(t):
        w = [(-t * v).exp() for v in d]
        total = sum(w)
        score = 1 / t - mean + sum(a*b for a, b in zip(d, w)) / total
        location = peak + width * (total / n).log() / t
        return score, location

    lo, hi = arb(1), arb(2*n*n)
    left, right = evaluate(lo)[1], evaluate(hi)[1]
    for _ in range(ctx.prec):
        if family == 'gumbel':
            pair = -left.union(right), width / lo.union(hi)
        else:
            loc = left.union(right)
            pair = lo.union(hi) / width, (loc if family == 'weibull' else -loc).exp()
        result = tuple(map(rounded, pair))
        if None not in result:
            return result
        mid = (lo + hi) / 2
        score, loc = evaluate(mid)
        if score > 0:
            lo, left = mid, loc
        elif score < 0:
            hi, right = mid, loc
        else:
            return None


def fit(sample, family='weibull', *, mu=0., precisions=(96, 192, 384, 768, 1536, 3072)):
    """Return the two rounded free coefficients in dossier order or raise."""
    x = sorted(map(float, sample))
    mu = float(mu)
    if family not in ('weibull', 'invweibull', 'frechet', 'gumbel'):
        raise ValueError('unknown family')
    if not isfinite(mu) or (family != 'frechet' and mu != 0):
        raise ValueError('only Frechet takes a finite threshold')
    if not x or not all(map(isfinite, x)) or (family != 'gumbel' and x[0] <= mu):
        raise ValueError('empty sample or outside support')
    if x[0] == x[-1]:
        raise ValueError('unbounded likelihood')
    for bits in precisions:
        with ctx.workprec(bits):
            answer = attempt(x, family, mu)
            if answer is not None:
                return answer
    raise ArithmeticError('rounding unresolved or output out of range')
