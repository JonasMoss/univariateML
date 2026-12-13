"""Paired Poisson strict-win checks for two-piece limits (NumPy and SciPy).

With d the displacement beyond the first arrival and y=d/A (A thin width),
the excess is d*(1-1/y) - sum phi(y*r_i/c), r_i=(1-U_i/d)_+, U_1=0.
Only y>1 can win. For a fixed trial y the penalty increases with d, so
the profiled gain anywhere on [a,b] is at most its value at a plus b-a.
For GED we instead test d > min_y sum phi(y*r_i/c)/(1-1/y), whose
right side is also increasing. This is a sign test, not an argmax search.

Intervals are screened in floating point with a margin. Later displacements
beyond the last cutoff can still win. Monte Carlo SEs do not cover that tail.
"""
import os
from math import gamma, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.special import beta

SEED, REPS = 20261213, 4096
MARGIN = 1e-9


def excess(d, u, nu, student):
    r = np.maximum(1-u/d[:, None], 0)
    if not student:
        # The minimum of y^nu/(1-1/y) occurs at y=1+1/nu.
        factor = (1+nu)*((1+1/nu)*gamma(1+1/nu))**nu
        return d-factor*(r**nu).sum(axis=1)

    # The loss in log y is strictly convex. Its derivative is
    # (nu+1)*sum(z/(1+z)) - d/y where z=(y*r/c)^2/nu.
    c = 2/(sqrt(nu)*beta(.5, nu/2))
    q = (r/c)**2/nu
    lo = np.ones_like(d)
    hi = np.maximum(1., d*(1+nu*c*c)/(nu+1))  # first mark alone suffices
    for _ in range(36):
        y = (lo+hi)/2
        z = q*y[:, None]**2
        positive = (nu+1)*(z/(1+z)).sum(axis=1) >= d/y
        hi = np.where(positive, y, hi)
        lo = np.where(positive, lo, y)
    # Convexity bounds missed gain by derivative at lo times log(hi/lo).
    z = q*lo[:, None]**2
    error = np.maximum(0, d/lo-(nu+1)*(z/(1+z)).sum(axis=1))*np.log(hi/lo)
    assert error.max() < MARGIN
    return d*(1-1/lo) - (nu+1)/2*np.log1p(z).sum(axis=1)


def scan(u, nu, student):
    win = np.zeros(REPS, dtype=bool)
    # Below 1 the first mark alone excludes a win for these shapes.
    assert excess(np.ones(1), np.zeros((1, 1)), nu, student)[0] < -MARGIN
    # Avoid a structural tie at d=4 for a lone GED shape-one mark.
    start = 1.
    ends = (2, 4.1, 8, 16, 32, 64, 128, 256, 512)

    for endpoint in ends:
        rows = np.flatnonzero(~win)
        a = np.full(len(rows), start)
        width = endpoint-start
        start = float(endpoint)
        k = np.searchsorted(u.min(axis=0), endpoint)
        assert k < u.shape[1]  # every mark relevant to this interval included
        while rows.size:
            score = excess(a, u[rows, :k], nu, student)
            win[rows[score > MARGIN]] = True
            keep = (~win[rows]) & (score+width >= -2*MARGIN)
            width /= 2
            assert width > 1e-10, "unresolved near tie"
            rows = np.tile(rows[keep], 2)
            a = np.concatenate((a[keep], a[keep]+width))
        if endpoint in (32, 128, 512):
            if not student and nu == 1:
                # Independent check. d - 2 sqrt(sum (d-U_i)_+) is convex
                # between knots, so it suffices to test knots and endpoint.
                x = np.minimum(u[:, :k+1], endpoint)
                area = np.arange(1, k+2)*x - x.cumsum(axis=1)
                assert np.array_equal(win, (x*x > 4*area).any(axis=1))
            yield win.sum()


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    gaps = rng.exponential(size=(REPS, 256))
    gaps[:, 0] = 0
    u = np.concatenate((gaps, rng.exponential(size=(REPS, 512))), axis=1).cumsum(axis=1)
    print(f"seed {SEED}, {REPS} paired draws, strict improvements over hard")
    print("model nu wins_to_32 wins_to_128 wins_to_512 fraction MC_SE")
    for name, shapes in (("SGED", (.5, 1, 2, 4)), ("SSTD", (3, 5, 10))):
        for nu in shapes:
            counts = list(scan(u, nu, name == "SSTD"))
            p = counts[-1]/REPS
            print(name, nu, *counts, f"{p:.6f}", f"{sqrt(p*(1-p)/REPS):.6f}",
                  flush=True)
