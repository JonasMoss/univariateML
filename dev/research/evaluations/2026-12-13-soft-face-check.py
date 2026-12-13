"""Finite Poisson grids for strict improvements over the fitted hard face.

Grid refinement can miss narrow improvements and widths outside [1.6, 20].
Dropping later arrivals inflates the smooth gains. The binomial standard
errors cover simulation noise only, not these opposing numerical effects.
"""
import os

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.special import log_ndtr

SEED = 20261213
REPS = 4096
WIDTHS = np.geomspace(1.6, 20, 33)  # even indices give the nested coarse grid


def arrivals(rng, rows):
    gaps = rng.exponential(size=(rows, 1024))
    gaps[:, 0] = 0  # recenter at first arrival
    return gaps.cumsum(axis=1)


def edge(u, p):
    return p*(np.euler_gamma-1 + np.log(p) - np.log(np.exp(-u/p).sum(axis=1)))


def sn(u, a):
    # In v=d/a the score decreases from a-sum(lambda(U/a)) to below
    # zero at v=a since the first arrival alone has lambda(-a)>a.
    x = u/a
    v = np.zeros(len(x))
    constant = 0.5*np.log(2*np.pi)
    for _ in range(20):
        z = x - v[:, None]
        logcdf = log_ndtr(z)
        mills = np.exp(-0.5*z*z - constant - logcdf)
        score = a - mills.sum(axis=1)
        if np.all((abs(score) < 1e-10) | ((v == 0) & (score <= 0))):
            return a*v + logcdf.sum(axis=1)
        curvature = (mills*(z+mills)).sum(axis=1)
        v = np.clip(v + score/curvature, 0, a)
    raise ArithmeticError("SN profile did not converge")


def experiment(rng, rows):
    left, right = arrivals(rng, rows), arrivals(rng, rows)
    l = np.array([edge(left, p) for p in WIDTHS])
    r = np.array([edge(right, p) for p in WIDTHS])
    # Reuse the left process for SN, keeping its first 384 arrivals.
    b = np.array([sn(left[:, :384], a) for a in WIDTHS])
    for step in (2, 1):
        ged = (l+r)[::step].max(axis=0) > 0
        # Each SGED edge can separately stay at its hard face.
        sged = (l[::step].max(axis=0) > 0) | (r[::step].max(axis=0) > 0)
        assert np.all(~ged | sged)
        yield np.stack((ged, sged, b[::step].max(axis=0) > 0))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    print(f"seed {SEED}, {REPS} paired draws, widths 1.6 to 20")
    hits = np.concatenate([list(experiment(rng, 128)) for _ in range(REPS//128)], axis=2)
    assert np.all(~hits[0] | hits[1])
    print("model widths wins fraction MC_SE")
    for name, paired in zip(("GED", "SGED", "SN"), hits.transpose(1, 0, 2)):
        for count, wins in zip((17, 33), paired):
            p = wins.mean()
            print(name, count, wins.sum(), f"{p:.6f}", f"{np.sqrt(p*(1-p)/REPS):.6f}")
