"""Numerical cross-checks for #96.

Use arbitrary-precision bisection on real profile scores independently
of the quadratic-field and rational-log cut tests. Compare the rounded
answers at two working precisions. Agreement gives numerical evidence only.
"""
from collections import Counter
from math import isfinite

from mpmath import mp


def _pig_moment(hist, mu, w):
    # E is the sum of the term-index expectations in the PIG dossier.
    # At the sample mean, w(1-w²) l'(w) = (1+w²) (E - n μ w).
    # Evaluate the polynomial terms directly from adjacent coefficients.
    inv_z = 2*w/(mu*(1-w*w))
    result = mp.zero
    for k, freq in hist.items():
        if k < 2:
            continue
        total = term = mp.one
        weighted = mp.zero
        for j in range(1, k):
            term *= (k-j)*(k+j-1)*inv_z/(2*j)
            total += term
            weighted += j*term
        result += freq*weighted/total
    return result


def _nb_score(hist, mu, r):
    # Profile the probability at fixed size. Keep the ratio in high
    # precision even when the rounded size differs from the true size.
    base = mp.digamma(r) + mp.log1p(mu/r)
    return mp.fsum(freq*(mp.digamma(r+k)-base) for k, freq in hist.items())


def _solve(family, hist, n, total, precision):
    with mp.workprec(precision):
        mu = mp.mpf(total)/n
        # Search in a bounded variable, w for PIG or r/(1+r) for NB.
        lo, hi = mp.zero, mp.one
        tolerance = mp.ldexp(mp.one, -(3*precision//5))
        for _ in range(precision-8):
            u = (lo+hi)/2
            if family == "pig":
                score = _pig_moment(hist, mu, u) - total*u
            else:
                score = _nb_score(hist, mu, u/(1-u))
            if score > 0:
                lo = u
            else:
                hi = u
            # Require extra bits for both endpoint distances because the
            # inverse maps have poles or zeros there.
            if hi-lo <= min(lo, 1-hi)*tolerance:
                break
        else:
            raise ArithmeticError("insufficient control precision")
        u = (lo+hi)/2
        if family == "pig":
            return float(mu), float(mu**2*(1-u)**2/(2*u))
        r = u/(1-u)
        return float(r), float(r/(r+mu))


def reference(family, xs):
    """Return numerical binary64 controls on strictly overdispersed counts."""
    if family not in ("pig", "nbinom"):
        raise ValueError("unknown family")
    if not xs or any(type(k) is not int or k < 0 for k in xs):
        raise ValueError("expected nonnegative integer counts")
    n, total = len(xs), sum(xs)
    if n*sum(k*k for k in xs) <= total*(n+total):
        raise ValueError("expected strict overdispersion")
    hist = Counter(xs)
    a, b = (_solve(family, hist, n, total, p) for p in (160, 256))
    if a != b or not all(isfinite(z) for z in b):
        raise ArithmeticError("unstable numerical control")
    return b
