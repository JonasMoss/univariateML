"""Integrate by changing variable to the standard normal variate.

The generic verifier differentiates the tails against the dossier density.
The normal roots are bracketed in arbitrary precision, independent of C++.
"""
from functools import lru_cache

import mpmath as mp

from quality.truth_reference import Reference, normal


special_points = {'epsilon': [0, -.35], 'delta': [.125, 4]}
extreme_parameter_sets = [
    {'epsilon': 0, 'delta': 1},
    {'epsilon': -2, 'delta': .25, 'sigma': 1e-6},
    {'epsilon': 712, 'delta': 1, 'sigma': 1e-300},
    {'epsilon': 1e6, 'delta': 1e6, 'mu': -1, 'sigma': .875},
]
quantile_inputs = [(True, -1e6), (True, -1e-24), (False, .5000000000000001)]


@lru_cache(maxsize=None)
def normal_root(lp, lower, digits):
    return Reference(normal).quantile(lp, lower)


def build(t):
    m, s, e, d = (t[k] for k in ('mu', 'sigma', 'epsilon', 'delta'))

    def tails(x):
        z = mp.sinh(d * mp.asinh((x-m)/s) - e)
        return normal(z)

    def quantile(lp, lower):
        z = normal_root(lp, lower, mp.mp.dps)
        return m + s * mp.sinh((mp.asinh(z) + e)/d)

    ref = Reference(tails)
    ref.quantile = quantile
    # The increasing substitution maps R onto R. The density divided
    # by dz/dx = d cosh(asinh(z)) / hypot(s,x-m) is the normal density.
    ref.normalization_identity = mp.mpf(1)
    return ref
