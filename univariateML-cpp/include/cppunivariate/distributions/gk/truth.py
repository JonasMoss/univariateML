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
    {'g': 0, 'k': 0},
    {'g': -.5, 'k': 0},
    {'g': .35, 'k': 0},
    {'g': 0, 'k': .2},
    {'g': -4, 'k': .001},
]
quantile_inputs = [(True, -1e6), (True, -1e-24), (False, .5000000000000001)]


@lru_cache(maxsize=None)
def normal_root(lp, lower, digits):
    return Reference(normal).quantile(lp, lower)


def build(t):
    m, s, g, k = (t[key] for key in ('mu', 'sigma', 'g', 'k'))
    lo, hi = -mp.inf, mp.inf
    c = mp.mpf(4)/5

    def transform(z):
        return (1+c*mp.tanh(g*z/2))*z*(1+z*z)**k

    def jacobian(z):
        a = g*z/2
        skew = 1+c*mp.tanh(a)
        return (1+z*z)**k * (skew*(1+2*k*z*z/(1+z*z)) + c*a*mp.sech(a)**2)

    @lru_cache(maxsize=256)
    def inverse(x):
        y = (x-m)/s
        if y == 0:
            return mp.mpf(0)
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
