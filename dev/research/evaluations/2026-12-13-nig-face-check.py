"""Check the normal cusp by profiling the IG face near the fitted normal.

The sign is the exact local inward derivative at a numerical stationary
point. This does not search all NIG maxima or certify the global comparison.
"""
import os

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.optimize import brentq

SEED, REPS = 20261214, 2048


def check(x):
    x = x - x.mean()
    x /= np.sqrt(np.mean(x*x))
    x2 = x*x
    x3 = x*x2

    def derivative(a):
        z = 1 + a*x
        r = np.mean(x2/z)
        return np.mean(x3/(z*z))/r + 3*a*r

    # Move from the normal in the improving direction. Stay away from
    # contact. brentq needs a sign change and does not enumerate roots.
    sign = np.sign(x3.mean())
    end = .95 / (-x.min() if sign > 0 else -x.max())
    if sign == 0 or sign*derivative(end) >= 0:
        return None
    a = brentq(derivative, min(0, end), max(0, end), xtol=1e-14)
    z = 1 + a*x
    r = np.mean(x2/z)
    gain = -.5*np.log(r) - 1.5*np.mean(np.log1p(a*x))
    # Require strict local negative curvature of the profile.
    r1 = -np.mean(x3/(z*z))
    r2 = 2*np.mean(x2*x2/(z*z*z))
    curvature = -.5*(r2/r - (r1/r)**2) + 1.5*np.mean(x2/(z*z))
    if curvature >= 0 or gain <= 0:
        return None
    u2 = x2/r
    score = np.mean((3 - 6*u2/z + (u2/z)**2)/z)
    reduced = r2/(2*r*r) - 3 - 15*a*a*r
    assert abs(score - reduced) < 1e-9
    excess = np.mean(x2*x2) - 3
    m3 = x3.mean()
    h5 = np.mean(x3*x2) - 10*m3
    correction = -5*m3*m3/3 - m3*h5
    return (score < 0, (score < 0) != (excess < 0),
            abs(score-excess)*np.sqrt(len(x)),
            abs(score-excess-correction)*np.sqrt(len(x)))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    print("seed", SEED, "per size", REPS)
    print("n checked negative disagree median_sqrt_n_abs_diff corrected")
    for n in (100, 1000, 10000):
        rows = [check(rng.standard_normal(n)) for _ in range(REPS)]
        a, b, c, d = zip(*(v for v in rows if v is not None))
        print(n, len(a), sum(a), sum(b), f"{np.median(c):.5f} {np.median(d):.5f}")
