"""Independent quantile inversion and implicit derivatives for the fit oracle."""
from functools import lru_cache

import mpmath as mp
import numpy as np
import sympy as sp


@lru_cache(maxsize=4096)
def _inverse(z, a, b, precision):
    # The precision is part of the cache key. The caller sets the context.
    def tail(p, t):
        return mp.expm1(t * mp.log(p)) / t if t else mp.log(p)

    if a > 0 and z <= -1/a:
        return mp.mpf(0) if a == 1 and z == -1 else mp.nan
    if b > 0 and z >= 1/b:
        return mp.mpf(1) if b == 1 and z == 1 else mp.nan
    lo, hi, p = mp.mpf(0), mp.mpf(1), mp.mpf('.5')
    # Newton on the smaller probability avoids iterating between the
    # last two representable numbers near one. Bisection can also
    # terminate on a bracket a few working-precision units wide.
    if z > tail(p, a) - tail(p, b):
        return 1 - _inverse(-z, b, a, precision)
    for _ in range(2 * precision + 32):
        residual = tail(p, a) - tail(1-p, b) - z
        step = residual / (p**(a-1) + (1-p)**(b-1))
        if abs(step) <= 8 * mp.eps * min(p, 1-p) or p-step == p:
            return p
        if residual < 0:
            lo = p
        else:
            hi = p
        if hi-lo <= 16 * mp.eps * p:
            return (lo+hi)/2
        p = p-step if lo < p-step < hi else (lo+hi)/2
        if p in (0, 1):
            break
    raise ArithmeticError("FKML quantile inversion lost precision")


def inverse(z, a, b):
    if any(isinstance(t, mp.mpf) for t in (z, a, b)):
        with mp.extraprec(32):
            result = _inverse(mp.mpf(z), mp.mpf(a), mp.mpf(b), mp.mp.prec)
        return +result
    if np.isscalar(z):
        return _scalar_inverse(float(z), float(a), float(b))
    return _vector_inverse(z, a, b)


@lru_cache(maxsize=4096)
def _scalar_inverse(z, a, b):
    # The independent symbolic Hessian repeats the same 500 inversions
    # in each entry. Keep only scalar keys, never mutable data arrays.
    return float(_vector_inverse(z, a, b))


def _vector_inverse(z, a, b):
    # Vectorized bisection in log odds for the numerical multistart search.
    def tail(logp, t):
        return np.expm1(t * logp) / t if t else logp

    z = np.asarray(z)
    lo, hi = -744., 744.
    for _ in range(64):
        mid = (lo + hi) / 2
        left = -np.logaddexp(0, -mid)
        right = -np.logaddexp(0, mid)
        below = tail(left, a) - tail(right, b) < z
        lo, hi = np.where(below, mid, lo), np.where(below, hi, mid)
    p = np.exp(-np.logaddexp(0, -(lo + hi) / 2))
    if a > 0:
        p = np.where(z < -1/a, np.nan, p)
    if b > 0:
        p = np.where(z > 1/b, np.nan, p)
    return p


class Probability(sp.Function):
    nargs = 3
    _imp_ = staticmethod(inverse)

    def fdiff(self, argindex=1):
        z, a, b = self.args
        u = Probability(z, a, b)
        slope = u**(a-1) + (1-u)**(b-1)
        if argindex == 1:
            return 1/slope
        p, t, sign = (u, a, -1) if argindex == 2 else (1-u, b, 1)
        logp = sp.log(p)
        # Keep the next term so that a second derivative at zero also
        # takes its continuous limiting value.
        dt = sp.Piecewise((logp**2/2 + t*logp**3/3, sp.Eq(t, 0)),
                          ((p**t * (t*logp-1)+1)/t**2, True))
        return sign * dt / slope


def log_density(symbols, x):
    mu, sigma, a, b = (symbols[k] for k in ('mu', 'sigma', 'a', 'b'))
    u = Probability((x-mu)/sigma, a, b)
    return -sp.log(sigma) - sp.log(u**(a-1) + (1-u)**(b-1))
