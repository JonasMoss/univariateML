"""Power-beta drift. Run from the checkout with Python 3, NumPy and SciPy.

Quadrature uses the original densities. The known-shape interval test
uses two score signs per sample, avoiding root-finding and optimizer error.
"""
import os
for name in ("OMP_NUM_THREADS", "MKL_NUM_THREADS", "OPENBLAS_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.special import ndtr, ndtri

SEED = 20261214
REPS = 4096
Z = ndtri(0.975)


def g(z):
    return -np.expm1(-z) / z if z else 1.


def metric(log_n, c, u=1., v=1.):
    """n H² for positive log endpoint shift u/sqrt(n log n)."""
    n = np.exp(log_n)
    a = 2 + c / log_n
    da = v / np.sqrt(n)
    t = u / np.sqrt(n * log_n)
    dx = np.expm1(t)

    def integrand(z):
        # y=exp(-z)=1-x. Use log1p even when a+da would round to a.
        dlog = np.log1p(da / a) - da*z - (a+da)*t
        dlog += (a-1+da)*np.log1p(dx*np.exp(z))
        return .5*a*(np.exp((log_n-z*a)/2)*np.expm1(dlog/2))**2

    cut = -np.log(dx)
    # Beyond cut + 70 the remaining density mass is negligible after scaling.
    common = sum(quad(integrand, l, r, epsabs=1e-12, epsrel=1e-11)[0]
                 for l, r in ((0., cut), (cut, cut+70)))
    strip = .5*n*np.exp((a+da)*np.log(-np.expm1(-t)))
    return common + strip


def covered(d, a, w):
    # True endpoint 1. Score decreases in trial b > max x.
    # A lower trial <= max x is automatically below the fitted endpoint.
    x = 1 - d

    def sign(t):
        gap = d + np.expm1(t)
        score = (a-1)*(x/np.maximum(gap, 1e-100)).mean(axis=1) - 1
        return (gap.min(axis=1) <= 0) | (score >= 0)

    return sign(-w) & ~sign(w)


def replay(n):
    rng = np.random.default_rng(SEED + n)
    log_n = np.log(n)
    for c in (-2., 0., .25, 2.):
        a = 2 + c/log_n
        j = log_n * g(c / a)
        width = Z / np.sqrt(n*j)
        hits = regular = 0
        batch = 64
        for _ in range(REPS // batch):
            d = rng.random((batch, n))**(1/a)
            hits += covered(d, a, width).sum()
            if c > 0:
                regular += covered(d, a, Z*np.sqrt((a-2)/(a*n))).sum()
        nominal = 2*ndtr(Z*np.sqrt(-np.expm1(-c/2)))-1 if c > 0 else None
        print(n, c, hits/REPS, regular/REPS if c > 0 else None, nominal)


if __name__ == "__main__":
    # Uniform density (a=1) on intervals [0,1] and [0,exp(t)].
    # This detects missed singular mass and normalization errors.
    for log_n in (4., 20.):
        t = 1 / np.sqrt(np.exp(log_n) * log_n)
        exact = -np.exp(log_n)*np.expm1(-t/2)
        np.testing.assert_allclose(metric(log_n, -log_n, v=0.), exact, rtol=1e-11)
    print("c, nH² at log n=10, 50, 200, 640, limit (u=v=1)")
    for c in (-2., 0., .25, 2.):
        expected = g(c/2)/8 + 1/32
        observed = [metric(t, c) for t in (10., 50., 200., 640.)]
        print(c, *observed, expected)
        assert abs(observed[-1] - expected) < .01
    print("n, c, corrected, regular, regular limit")
    for n in (256, 4096):
        replay(n)
