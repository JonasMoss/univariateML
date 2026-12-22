"""Implicit FKML density checked by differentiating its quantile and CDF."""
from functools import lru_cache
import mpmath as mp
from quality.truth_reference import Reference, pair

special_points = {'a': [-1e-10, 1e-10], 'b': [-1e-10, 1e-10]}
boundary_parameter_sets = [
    {'a': 1., 'b': 1.}, {'a': 1., 'b': -1.}, {'a': -1., 'b': 1.},
    {'a': -.5, 'b': .5}, {'a': .6, 'b': .9}, {'a': .14, 'b': .14},
]


def build(t):
    mu, sigma, a, b = (t[key] for key in ('mu', 'sigma', 'a', 'b'))
    lo = mu - sigma/a if a > 0 else -mp.inf
    hi = mu + sigma/b if b > 0 else mp.inf

    def primitive(shape, lp):
        return mp.expm1(shape * lp) / shape if shape else lp

    def quantile(lp, lower):
        if lp == -mp.inf:
            return lo if lower else hi
        if lp == 0:
            return hi if lower else lo
        left, right = pair(lp, lower)
        return mu + sigma * (primitive(a, left) - primitive(b, right))

    # Invert on the entire logit line, independent of the C++ choice of
    # tail and of its finite-support residual. Cache the density probes.
    def logs(logit):
        z = abs(logit)
        return pair(-z - mp.log1p(mp.exp(-z)), logit <= 0)

    @lru_cache(maxsize=256)
    def tails(x):
        target = (x - mu) / sigma
        if not a and not b:
            return logs(target)

        def below(logit):
            left, right = logs(logit)
            return primitive(a, left) - primitive(b, right) < target

        # On an exponential tail the opposite primitive is O(exp(-|z|)).
        if (not a and target < -10000) or (not b and target > 10000):
            return pair(-abs(target), target < 0)
        low, high = mp.mpf(-1), mp.mpf(1)
        while below(high):
            high *= 2
        while not below(low):
            low *= 2
        for _ in range(168):
            mid = (low + high) / 2
            if below(mid):
                low = mid
            else:
                high = mid
        return logs((low + high) / 2)

    def log_density(x):
        if x == lo or x == hi:
            shape = a if x == lo else b
            return -mp.log(2*sigma) if shape == 1 else -mp.inf
        left, right = tails(x)
        l, r = (a - 1) * left, (b - 1) * right
        return -mp.log(sigma) - max(l, r) - mp.log1p(mp.exp(-abs(l-r)))

    def integrand(u):
        # Density at Q(u) times a numerical derivative of Q.
        density = 1 / (sigma * (u**(a-1) + (1-u)**(b-1)))
        return density * mp.diff(lambda v: quantile(mp.log(v), True), u)

    result = Reference(tails, lo, hi, log_density=log_density)
    result.quantile = quantile
    result.normalization_integrand = integrand
    result.numerical_tails = True
    return result
