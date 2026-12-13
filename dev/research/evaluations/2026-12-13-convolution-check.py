"""Poisson limit diagnostics for double Pareto, EMG and Bhattacharjee.

Reuse the draws of 2026-12-13-soft-face-check.py. A finite Gaussian width
grid can miss improvements, while dropping arrivals inflates gains. Binomial
MC errors quantify neither effect. The Pareto scan can miss later winners.
"""
import os

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.special import log_ndtr

SEED, REPS = 20261213, 4096
WIDTHS = np.geomspace(1.6, 20, 33)


def profile(u, a):
    # Optimize v=displacement/a relative to first contact. A negative v on
    # one edge may still give a joint win for Bhattacharjee with free centre.
    k = int(np.searchsorted(u.min(axis=0), a*(a+12)))
    x = u[:, :k]/a
    v = np.zeros(len(x))
    for _ in range(30):
        z = x - v[:, None]
        logcdf = log_ndtr(z)
        mills = np.exp(-0.5*z*z - 0.5*np.log(2*np.pi) - logcdf)
        score = a - mills.sum(axis=1)
        if np.max(abs(score)) < 1e-10:
            return a*v + logcdf.sum(axis=1)
        v += score/(mills*(z+mills)).sum(axis=1)
    raise ArithmeticError("profile did not converge")


def experiment(rng, rows):
    left, right = rng.exponential(size=(2, rows, 1024))
    # Use both independent gap streams after removing first arrivals.
    e = np.concatenate((left[:, 1:], right[:, 1:]), axis=1)
    b = e.cumsum(axis=1)
    a = (e*np.arange(1, e.shape[1]+1)).cumsum(axis=1)
    gain = b - 2*np.sqrt(a)

    # Equal displacements pool both Poisson processes. Double depths and
    # width to recover unit intensity and linear gain coefficient one.
    l, r = left.cumsum(axis=1), right.cumsum(axis=1)
    pooled = 2*np.sort(np.concatenate((l, r), axis=1), axis=1)
    processes = np.concatenate([x[:, :384]-x[:, :1] for x in (l, r, pooled)])
    values = []
    for width in WIDTHS:
        # The optimizer v is below width by the first mark alone.
        # Skip marks beyond width*(width+12) inside the retained 384.
        values.append(profile(processes, width))
    lg, rg, held = np.split(np.array(values), 3, axis=1)
    for step, knots in ((2, 256), (1, 2046)):
        best = gain[:, :knots].argmax(axis=1)
        win = gain[np.arange(rows), best] > 0
        assert not np.any(win & (best == 0))
        yield np.stack((win, lg[::step].max(axis=0) > 0,
                        (lg+rg)[::step].max(axis=0) > 0,
                        held[::step].max(axis=0) > 0))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    print(f"seed {SEED}, {REPS} draws, widths 1.6 to 20 (held centre 0.8 to 10)")
    hits = np.concatenate([list(experiment(rng, 128)) for _ in range(REPS//128)], axis=2)
    assert np.all(~hits[0] | hits[1])
    print("model knots_or_widths wins fraction MC_SE")
    for name, paired in zip(("dblpareto", "EMG", "Bhatt_free", "Bhatt_held"),
                            hits.transpose(1, 0, 2)):
        for count, wins in zip((256, 2046) if name == "dblpareto" else (17, 33), paired):
            p = wins.mean()
            print(name, count, wins.sum(), f"{p:.6f}", f"{np.sqrt(p*(1-p)/REPS):.6f}")
