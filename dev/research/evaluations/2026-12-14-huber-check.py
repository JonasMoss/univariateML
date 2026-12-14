"""Huber at both faces. Run with Python 3, NumPy and SciPy.

Finite comparisons fix the two regular coordinates at truth. They use
exact iid sampling conditional on the number of affected observations.
All maxima here are grid diagnostics, not certified optimization.
"""
import os

for key in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[key] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import erf, ndtr, ndtri

SEED = 20261214
ROOT = np.sqrt(2 * np.pi)


def phi(x):
    return np.exp(-x * x / 2) / ROOT


def normalizer(a):
    return np.log1p(2 * (phi(a) / a - ndtr(-a)))


def laplace_normalizer(h):
    return np.log(np.exp(-h) + np.exp(-h / 2) * np.sqrt(np.pi * h / 2)
                  * erf(np.sqrt(h / 2)))


def squares(values, cut):
    """Sum positive-part squares (cut - value)_+^2 for each cut."""
    x = np.sort(values)
    j = np.searchsorted(x, cut)
    return (j * cut**2 - 2 * cut * np.r_[0., x.cumsum()][j]
            + np.r_[0., (x * x).cumsum()][j])


def direct_check(rng):
    # Compare against the original piecewise Huber density, including scale.
    e = np.linspace(.1, 4, 64)
    integral = ROOT * erf(e / np.sqrt(2)) + 2 * np.exp(-e**2 / 2) / e
    for normal in (True, False):
        x = np.abs(rng.normal(size=1024) if normal else rng.laplace(size=1024))
        sigma = 1 if normal else e
        z = x[:, None] / sigma
        loss = np.where(z <= e, z**2 / 2, e * (z - e / 2))
        ll = -loss.sum(axis=0) - len(x) * np.log(sigma * integral)
        if normal:
            face = -(x**2 / 2 + np.log(ROOT)).sum()
            gain = squares(-x, -e) / 2 - len(x) * normalizer(e)
        else:
            face = -(x + np.log(2)).sum()
            gain = -squares(x, e**2) / (2 * e**2) - len(x) * laplace_normalizer(e**2)
        error = np.abs(ll - face - gain).max()
        print("direct error", "normal" if normal else "Laplace", error)
        assert error < 1e-9


def finite(rng, normal, n, reps=2048):
    """Check the gain at t=0 or u=2, and scan for a strict gain."""
    if normal:
        b = brentq(lambda x: n * phi(x) - x**5, .1, 20.)
        a = b + np.arange(-1., 24.01, .125) / b
        p = 2 * ndtr(-a[0])
        offset = n * normalizer(a)
        j = 8

        def sample(k):
            x = ndtri(p * rng.random(k) / 2)  # minus absolute value
            return squares(x, -a) / 2 - offset

        def moment(i):
            return quad(lambda v: 2 * phi(b + v / b) * (v**2 / (2 * b**2))**i / b,
                        0, np.inf, epsabs=1e-30)[0]
    else:
        h = np.arange(.0625, 12.01, .0625) * n**(-1/3)
        p = -np.expm1(-h[-1])
        offset = n * laplace_normalizer(h)
        j = 31

        def sample(k):
            x = -np.log1p(-p * rng.random(k))
            return -squares(x, h) / (2 * h) - offset

        def moment(i):
            return quad(lambda v: np.exp(-v) * (-(h[j] - v)**2 / (2 * h[j]))**i,
                        0, h[j])[0]

    mean = moment(1)
    expected = n * mean - offset[j]
    variance = n * (moment(2) - mean**2)
    gains = np.array([sample(k) for k in rng.binomial(n, p, reps)])
    actual = gains[:, j]
    assert abs(actual.mean() - expected) < 6 * np.sqrt(variance / reps)
    print(n, "predicted/observed mean and variance, any gain",
          np.round([expected, actual.mean(), variance, actual.var(ddof=1),
                    (gains.max(axis=1) > 0).mean()], 5))


def limit(rng, normal, reps=16384):
    # Standardize before factorization. The two stationary correlations
    # follow from K(s,t) and the integral of k_u k_v respectively.
    if normal:
        grid = np.r_[np.arange(-3, 30, 1/16), np.arange(30, 120.01, .5)]
        central = grid <= 30
        d = np.abs(grid[:, None] - grid)
        corr = np.exp(-d / 2) * (1 + d / 2 + d**2 / 12)
        var = 12 * np.exp(-grid)
    else:
        grid = np.r_[np.arange(-48, -12, .25), np.arange(-12, 3.01, 1/32)]
        central = grid >= -12
        r = np.exp(-np.abs(grid[:, None] - grid))
        corr = np.sqrt(r) * (10 - 5 * r + r**2) / 6
        grid = np.exp(grid)
        var = grid**3 / 20
    factor = np.linalg.cholesky(corr)
    gains = (rng.standard_normal((reps, len(grid))) @ factor.T)
    gains *= np.sqrt(var)
    gains -= var / 2
    print("central grid positive fraction", (gains[:, central].max(axis=1) > 0).mean())
    for stride in (2, 1):
        subsample = gains[:, ::stride]
        best = subsample.max(axis=1)
        loc = grid[::stride][subsample.argmax(axis=1)]
        print("stride", stride, "positive fraction, median gain, median argmax if positive",
              np.round([(best > 0).mean(), np.median(np.maximum(0, best)),
                        np.median(loc[best > 0])], 6))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    direct_check(rng)
    for normal in (True, False):
        print("normal at t=0" if normal else "Laplace at u=2")
        for n in ((1024, 65536, 10**12) if normal else (1024, 16384, 65536)):
            finite(rng, normal, n)
        limit(rng, normal)
