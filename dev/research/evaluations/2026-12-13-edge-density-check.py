"""Shifted generalized gamma, fixed g and unit scale. Requires NumPy and SciPy."""
import os
from math import exp, gamma, log, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.optimize import brentq
from scipy.special import digamma, polygamma


def profile(d, g, u):
    # d excludes the minimum. Keep its log clearance u even if exp(u) vanishes.
    n = d.size + 1
    t = exp(u)
    y = d + t
    target = g * (u + np.log(y).sum()) / n
    a = brentq(lambda v: digamma(v) - target, 1e-8, 100, xtol=1e-14)
    delta = g*a - 1
    r = t/y
    b = 1 + r.sum()
    v = r * y**g
    score = delta*b - g*(exp(g*u) + v.sum())
    # Shape curvature is strictly negative. The profile curvature determines
    # the remaining Hessian sign by the Schur complement.
    curvature = (b*b*g*g/(n*polygamma(1, a)) + delta*(r*(1-r)).sum()
                 - g*(g*exp(g*u) + (v*(1+(g-1)*r)).sum()))
    return score, curvature, delta


def check(g, n, reps, rng):
    power = max(1.5, 0.5/g)
    c = g/gamma(1/g)
    info = polygamma(1, 1/g)/g**2
    positive = mismatch = 0
    errors = []
    for _ in range(reps):
        x = rng.gamma(1/g, size=n)**(1/g)
        s = (np.log(x).sum() - n*digamma(1/g)/g)/sqrt(n)
        z = s/info
        positive += int(z > 0)
        m = x.min()
        d = x[x > m] - m
        assert d.size == n-1

        def score(u):
            return profile(d, g, u)[0]

        # Independent of the oracle sign. A missed bracket is inconclusive.
        lo, mid, hi = -10*sqrt(n*info), -(power+1)*log(n), 0
        pair = score(mid) > 0 and score(lo) < 0 and score(hi) < 0
        mismatch += int(pair != (z > 0))
        if not pair:
            continue
        saddle = brentq(score, lo, mid)
        peak = brentq(score, mid, hi)
        for u, sign in ((saddle, 1), (peak, -1)):
            residual, curvature, delta = profile(d, g, u)
            assert abs(residual) < 1e-9 and sign*curvature > 0
            # At the saddle the positive excess can round to zero.
            assert delta > 0 if sign < 0 else delta >= -1e-12
        w = exp(peak + power*log(n))
        f = (c*w if g >= 1/3 else 0) + (g*w**g if g <= 1/3 else 0)
        errors.append([abs(f-z), abs(-saddle/sqrt(n)-s), abs(sqrt(n)*delta-z)])
    assert errors
    print(f"{g:.4f} {n:6d} {reps:4d} {positive:4d} {len(errors):4d} {mismatch:4d}",
          " ".join(f"{v:.5f}" for v in np.median(errors, axis=0)), flush=True)


if __name__ == "__main__":
    rng = np.random.default_rng(20261213)
    print("g n reps Zpositive pairs mismatch median_F_error median_saddle_error median_peak_shape_error")
    for g in (1/4, 1/3, 1):
        for n, reps in ((1024, 512), (16384, 256), (131072, 64)):
            check(g, n, reps, rng)
