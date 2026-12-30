"""Inverse-normal coordinate and implicit derivatives for the ML oracle.

The independent optimizer uses vectorized bisection. The high-precision
reference solves the original transformation again with mpmath.
"""
from functools import lru_cache
import math

import mpmath as mp
import numpy as np
import sympy as sp


def transform(z, g, h, lib):
    base = lib.expm1(g*z)/g if g else z
    return base*lib.exp(h*z*z/2)


@lru_cache(maxsize=32768)
def root(y, g, h, digits):
    if not y:
        return mp.mpf(0)
    lo, hi = mp.mpf(-1), mp.mpf(1)
    if h == 0:
        return mp.log1p(g*y)/g if g else y
    while transform(lo, g, h, mp) > y:
        lo *= 2
    while transform(hi, g, h, mp) < y:
        hi *= 2
    for _ in range(18):
        mid = (lo+hi)/2
        if transform(mid, g, h, mp) < y:
            lo = mid
        else:
            hi = mid
    return mp.findroot(lambda z: transform(z, g, h, mp)-y, (lo, hi))


@lru_cache(maxsize=4096)
def scalar_root(y, g, h):
    lo, hi = -1., 1.
    for _ in range(64):
        if transform(lo, g, h, math) > y:
            lo *= 2
        elif transform(hi, g, h, math) < y:
            hi *= 2
        else:
            break
    else:
        raise ValueError("Unable to bracket the normal coordinate")
    for _ in range(64):
        mid = (lo+hi)/2
        if transform(mid, g, h, math) < y:
            lo = mid
        else:
            hi = mid
    return (lo+hi)/2


def inverse(y, g, h):
    if isinstance(y, mp.mpf):
        return root(y, g, h, mp.mp.dps)
    if np.isscalar(y):
        return scalar_root(y, g, h)
    y = np.asarray(y)
    lo, hi = np.full_like(y, -1., dtype=float), np.full_like(y, 1., dtype=float)
    with np.errstate(over='ignore', invalid='ignore'):
        for _ in range(64):
            less = transform(lo, g, h, np) > y
            more = transform(hi, g, h, np) < y
            if not (np.any(less) or np.any(more)):
                break
            lo = np.where(less, lo*2, lo)
            hi = np.where(more, hi*2, hi)
        else:
            raise ValueError("Unable to bracket the normal coordinate")
        for _ in range(64):
            mid = (lo+hi)/2
            mask = transform(mid, g, h, np) < y
            lo, hi = np.where(mask, mid, lo), np.where(mask, hi, mid)
    return (lo+hi)/2


def derivative(z, g, h):
    base = sp.Piecewise((z, sp.Eq(g, 0)), ((sp.exp(g*z)-1)/g, True))
    return (sp.exp(g*z)+h*z*base)*sp.exp(h*z*z/2)


class Z(sp.Function):
    nargs = 3
    _imp_ = staticmethod(inverse)

    def fdiff(self, argindex=1):
        y, g, h = self.args
        z = Z(y, g, h)
        jac = derivative(z, g, h)
        if argindex == 1:
            return 1/jac
        if argindex == 2:
            change = sp.Piecewise((z*z/2, sp.Eq(g, 0)),
                                  (((g*z-1)*sp.exp(g*z)+1)/g**2, True))
            return -change*sp.exp(h*z*z/2)/jac
        return -y*z*z/(2*jac)


def log_density(symbols, x):
    m, s, g, h = (symbols[key] for key in ('mu', 'sigma', 'g', 'h'))
    z = Z((x-m)/s, g, h)
    return -z*z/2 - sp.log(2*sp.pi)/2 - sp.log(s) - sp.log(derivative(z, g, h))
