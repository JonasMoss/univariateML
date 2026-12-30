"""Independent Poisson-lognormal masses and likelihood derivatives.

On z+i*a the magnitude of the kth Poisson mass is sec(a*s)^k times
a Poisson mass with rate exp(m+s*z)*cos(a*s). The normal factor costs
exp(a*a/2). Hence the two contour integrals are bounded by that product
and the infinite trapezoid error by twice the bound divided by
exp(2*pi*a/h)-1. Truncation costs at most the two normal tails because
each real conditional mass is at most one.
"""
from functools import lru_cache
import mpmath as mp
import sympy as sp
from sympy.core.function import ArgumentIndexError


@lru_cache(maxsize=64)
def masses(m, s, last, digits):
    with mp.workdps(digits + 10):
        m, s = mp.mpf(m), mp.mpf(s)
        if s == 0:
            return [mp.exp(k*m-mp.exp(m)-mp.loggamma(k+1)) for k in range(last+1)]
        height = (digits+3)*mp.log(10)
        a = min(mp.mpf(2), 1/s)
        h = 2*mp.pi*a/(height+a*a/2-last*mp.log(mp.cos(a*s)))
        count = int(mp.ceil(mp.sqrt(2*height)/h))
        out = [mp.mpf(0)]*(last+1)
        norm = h/mp.sqrt(2*mp.pi)
        for j in range(-count, count+1):
            z = j*h
            rate = mp.exp(m+s*z)
            term = norm*mp.exp(-z*z/2-rate)
            for k in range(last+1):
                out[k] += term
                term = term*rate/(k+1)
        return out


def evaluate(k, m, s):
    if any(isinstance(v, mp.mpf) for v in (k,m,s)):
        if k < 0 or k != int(k):
            return -mp.inf
        last = max(32, 1 << int(k).bit_length())
        digits = mp.mp.dps + 12
        for _ in range(4):
            p = masses(m,s,last,digits)[int(k)]
            if p > mp.power(10,mp.mp.dps-digits-2):
                return mp.log(p)
            digits += max(16, int(-mp.log10(p))+4)
        raise ArithmeticError('Poisson-lognormal quadrature precision')
    # Array path for the double-precision multistart harness.
    import numpy as np
    from scipy.special import gammaln, logsumexp
    values, inverse = np.unique(np.atleast_1d(k), return_inverse=True)
    if not np.isfinite(m+s) or s<0 or s>100 or abs(m)>500:
        return np.full_like(k,-np.inf,dtype=float)
    h = .35/(max(1,s)*np.sqrt(1+np.max(values)))
    z = np.arange(-16,16,h)
    y = m+s*z
    weights = np.log(h/np.sqrt(2*np.pi))-z*z/2-np.exp(y)
    out = logsumexp(values[:,None]*y+weights, axis=1)-gammaln(values+1)
    return out[inverse].reshape(np.shape(k)) if np.ndim(k) else float(out[0])


class LogPL(sp.Function):
    _imp_ = staticmethod(evaluate)

    def fdiff(self, argindex=1):
        k,m,s = self.args
        ratio = (k+1)*sp.exp(LogPL(k+1,m,s)-self)
        if argindex == 2:
            return k-ratio
        if argindex == 3:
            return s*(k**2-(2*k+1)*ratio+(k+1)*(k+2)*sp.exp(LogPL(k+2,m,s)-self))
        raise ArgumentIndexError(self,argindex)


def log_density(symbols,x):
    return LogPL(x,symbols['meanlog'],symbols['sdlog'])
