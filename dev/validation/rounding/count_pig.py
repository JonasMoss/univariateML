"""Exact Poisson–inverse Gaussian shape comparisons at rational cuts.

The PIG dossier proves strict profile concavity in w and that mean is
the sample mean μ. Put t = λ/μ, z² = t² + 2λ and q = t/z. Substituting
in the dossier's score gives F = (1 + t/μ)(z + mean(E) - μ - t).
Since w decreases in λ, the sign of -F tells whether to increase λ.
Everything below uses integers after forming μ, t and z².
"""
from collections import Counter
from fractions import Fraction

# A pair (a,b) represents a + b sqrt(d). The representation need not
# be unique. No inverse or conjugate is required, even for square d.
Pair = tuple[int, int]


def _sign(x: Pair, d: int) -> int:
    a, b = x
    if a == 0 or b == 0 or (a > 0) == (b > 0):
        return (a + b > 0) - (a + b < 0)
    diff = a*a - d*b*b
    return ((diff > 0) - (diff < 0)) * (1 if a > 0 else -1)


def _mul(x: Pair, y: Pair, d: int) -> Pair:
    a, b = x
    c, e = y
    return a*c + b*e*d, a*e + b*c


def _sum(terms: list[tuple[Pair, Pair]], d: int) -> tuple[Pair, Pair]:
    """Sum numerator/denominator pairs in a balanced tree."""
    if len(terms) == 1:
        return terms[0]
    i = len(terms)//2
    x, p = _sum(terms[:i], d)
    y, q = _sum(terms[i:], d)
    u, v = _mul(x, q, d)
    r, s = _mul(y, p, d)
    return (u+r, v+s), _mul(p, q, d)


def shape_sign(xs: tuple[int, ...], cut: Fraction) -> int:
    """Compare the unique finite joint MLE shape with a positive cut.

    Return +1 above, -1 below, 0 at equality. Callers set the work
    budget before entry. Recurrence length is the largest count.
    """
    if not isinstance(cut, Fraction) or cut <= 0:
        raise ValueError("expected a positive rational shape cut")
    if not xs or any(type(k) is not int or k < 0 for k in xs):
        raise ValueError("expected nonempty nonnegative integer counts")
    freq = Counter(xs)
    n, total = len(xs), sum(xs)
    if n*sum(k*(k-1)*c for k, c in freq.items()) <= total*total:
        raise ValueError("expected overdispersion")
    mu = Fraction(total, n)
    t = cut/mu
    z2 = t*t + 2*cut
    N, D = z2.numerator, z2.denominator
    d = N*D  # z = sqrt(d)/D

    # B_m = z^m Q_m(1/z), B_0 = 1, B_1 = z+1. For m=k-1 >= 1,
    # B_m = (2m-1) B_{m-1} + z² B_{m-2} (m >= 2) and
    # B'_m = B_m - z B_{m-1}, directly from the coefficients. Thus
    # E_k = m - z B'_m/B_m = m-z + z² B_{m-1}/B_m.
    # Counts 0 and 1 both contribute E_k = 0.
    levels = {k-1: c for k, c in freq.items() if k >= 2}
    base = n*(mu+t) - sum(m*c for m, c in levels.items())
    left = n - sum(levels.values())
    terms = [((base.numerator*D, -left*base.denominator), (base.denominator*D, 0))]

    # C_m = D^ceil(m/2) B_m. All C_m are positive. Keep each ratio
    # once, weighted by its multiplicity, then clear denominators.
    prev, cur = (1, 0), (D, 1)
    for m in range(1, max(levels)+1):
        if m > 1:
            h = (2*m-1)*(D if m % 2 else 1)
            prev, cur = cur, (h*cur[0] + N*prev[0], h*cur[1] + N*prev[1])
        if m in levels:
            a = -levels[m]*N
            b = 1 if m % 2 else D
            terms.append(((a*prev[0], a*prev[1]), (b*cur[0], b*cur[1])))
    numerator, _ = _sum(terms, d)
    return _sign(numerator, d)
