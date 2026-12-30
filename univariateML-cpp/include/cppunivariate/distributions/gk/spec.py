"""Inverse-normal coordinate and implicit derivatives for the ML oracle.

The independent optimizer uses vectorized bisection. The high-precision
reference solves the original transformation again with mpmath.
"""
from functools import lru_cache
import math

import mpmath as mp
import numpy as np
import sympy as sp


def transform(z, g, k, lib):
    return z*(1+4*lib.tanh(g*z/2)/5)*(1+z*z)**k


@lru_cache(maxsize=32768)
def root(y, g, k, digits):
    if not y:
        return mp.mpf(0)
    lo, hi = mp.mpf(-1), mp.mpf(1)
    while transform(lo, g, k, mp) > y:
        lo *= 2
    while transform(hi, g, k, mp) < y:
        hi *= 2
    for _ in range(18):
        mid = (lo+hi)/2
        if transform(mid, g, k, mp) < y:
            lo = mid
        else:
            hi = mid
    return mp.findroot(lambda z: transform(z, g, k, mp)-y, (lo, hi))


@lru_cache(maxsize=4096)
def scalar_root(y, g, k):
    lo, hi = -1., 1.
    for _ in range(64):
        if transform(lo, g, k, math) > y:
            lo *= 2
        elif transform(hi, g, k, math) < y:
            hi *= 2
        else:
            break
    else:
        raise ValueError("Unable to bracket the normal coordinate")
    for _ in range(64):
        mid = (lo+hi)/2
        if transform(mid, g, k, math) < y:
            lo = mid
        else:
            hi = mid
    return (lo+hi)/2


def inverse(y, g, k):
    if isinstance(y, mp.mpf):
        return root(y, g, k, mp.mp.dps)
    if np.isscalar(y):
        return scalar_root(y, g, k)
    y = np.asarray(y)
    lo, hi = np.full_like(y, -1., dtype=float), np.full_like(y, 1., dtype=float)
    with np.errstate(over='ignore', invalid='ignore'):
        for _ in range(64):
            less = transform(lo, g, k, np) > y
            more = transform(hi, g, k, np) < y
            if not (np.any(less) or np.any(more)):
                break
            lo = np.where(less, lo*2, lo)
            hi = np.where(more, hi*2, hi)
        else:
            raise ValueError("Unable to bracket the normal coordinate")
        for _ in range(64):
            mid = (lo+hi)/2
            mask = transform(mid, g, k, np) < y
            lo, hi = np.where(mask, mid, lo), np.where(mask, hi, mid)
    return (lo+hi)/2


def derivative(z, g, k):
    a = sp.tanh(g*z/2)
    return (1+z*z)**k * ((1+4*a/5)*(1+2*k*z*z/(1+z*z)) + 2*g*z*(1-a*a)/5)


class Z(sp.Function):
    nargs = 3
    _imp_ = staticmethod(inverse)

    def fdiff(self, argindex=1):
        y, g, k = self.args
        z = Z(y, g, k)
        jac = derivative(z, g, k)
        if argindex == 1:
            return 1/jac
        if argindex == 2:
            change = 2*z*z*(1+z*z)**k*(1-sp.tanh(g*z/2)**2)/5
            return -change/jac
        return -y*sp.log(1+z*z)/jac


def log_density(symbols, x):
    m, s, g, k = (symbols[key] for key in ('mu', 'sigma', 'g', 'k'))
    z = Z((x-m)/s, g, k)
    return -z*z/2 - sp.log(2*sp.pi)/2 - sp.log(s) - sp.log(derivative(z, g, k))
