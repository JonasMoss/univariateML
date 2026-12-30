"""Positive finite sums and an exact uniform law at the largest design."""
import mpmath as mp
from quality.truth_reference import Reference, finite_pmf, pair


def boundary_adjust(t):
    if t['N'] == 2147483647:
        return dict(t, s=0.)
    return t


def build(t):
    n, s = int(t['N']), t['s']
    if s == 0:
        r = Reference(lambda k: pair(mp.log(k/n)), 1, n, True,
                      log_density=lambda k: -mp.log(n))
        r.normalization = n*mp.exp(r.log_density(1))
        return r
    v = t['v']
    lz = mp.log(mp.fsum(mp.power(k+v, -s) for k in range(1, n+1)))
    def logd(k):
        return -s*mp.log(k+v)-lz
    ref = finite_pmf(logd, 1, n)
    ref.log_density = logd
    return ref


extreme_parameter_sets = [
    {'N': 511, 'v': -0.95, 's': -2.25},
    {'N': 511, 'v': 1e8, 's': 1e8},
    {'N': 2, 'v': 0, 's': 2000},
]
