"""Independent mpmath bisection of the normal quantile transform.

Normalization follows from substitution into the normal density. The
verification harness independently differentiates both implicit tails
against the analytic Jacobian at four interior probabilities.
"""
from functools import lru_cache

import mpmath as mp
from quality.truth_reference import Reference, normal


special_points = {'g': [0, -.35]}
extreme_parameter_sets = [
    {'g': 0, 'h': 0},
    {'g': -.5, 'h': 0},
    {'g': .35, 'h': 0},
    {'g': 0, 'h': .2},
    {'g': -4, 'h': .001},
]
quantile_inputs = [(True, -1e6), (True, -1e-24), (False, .5000000000000001)]


@lru_cache(maxsize=None)
def normal_root(lp, lower, digits):
    return Reference(normal).quantile(lp, lower)


def build(t):
    m, s, g, h = (t[key] for key in ('mu', 'sigma', 'g', 'h'))
    lo, hi = -mp.inf, mp.inf
    if h == 0 and g > 0:
        lo = m-s/g
    if h == 0 and g < 0:
        hi = m-s/g

    def base(z):
        return mp.expm1(g*z)/g if g else z

    def transform(z):
        return base(z)*mp.exp(h*z*z/2)

    def jacobian(z):
        return (mp.exp(g*z) + h*z*base(z))*mp.exp(h*z*z/2)

    @lru_cache(maxsize=256)
    def inverse(x):
        y = (x-m)/s
        if y == 0:
            return mp.mpf(0)
        if h == 0:
            return mp.log1p(g*y)/g if g else y
        sign = mp.sign(y)
        left, right = mp.mpf(0), mp.mpf(1)
        while sign*transform(sign*right) < abs(y):
            right *= 2
        while sign*transform(sign*(right/2)) > abs(y):
            right /= 2
        for _ in range(200):
            mid = (left+right)/2
            if sign*transform(sign*mid) < abs(y):
                left = mid
            else:
                right = mid
        return sign*(left+right)/2

    def quantile(lp, lower):
        if lp == -mp.inf:
            return lo if lower else hi
        if lp == 0:
            return hi if lower else lo
        return m+s*transform(normal_root(lp, lower, mp.mp.dps))

    def log_density(x):
        if x <= lo or x >= hi:
            return -mp.inf
        z = inverse(x)
        return -z*z/2-mp.log(2*mp.pi)/2-mp.log(s*jacobian(z))

    ref = Reference(lambda x: normal(inverse(x)), lo, hi, log_density=log_density)
    ref.numerical_tails = True
    ref.quantile = quantile
    ref.normalization_identity = mp.mpf(1)
    return ref
