"""Numerical checks for location.md and lomax.md: the log-concave location bound and full Lomax fits.

About a minute on four cores.
"""
from multiprocessing import Pool

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, minimize_scalar
from scipy.stats import chi2

CRIT1, CRIT2 = chi2.ppf(0.95, 1), chi2.ppf(0.95, 2)
softplus = lambda u: np.logaddexp(0, u)


def conditional_tail(loglik, c, lo=-60.0, hi=60.0):
    """P(D > c | configuration) in a location model, from the normalized likelihood."""
    best = minimize_scalar(lambda t: -loglik(t), bounds=(lo, hi), method="bounded", options={"xatol": 1e-10})
    t0, top = best.x, -best.fun
    f = lambda t: np.exp(loglik(t) - top)
    g = lambda t: loglik(t) - top + c / 2
    a, b = brentq(g, lo, t0), brentq(g, t0, hi)
    out = quad(f, lo, a, limit=200)[0] + quad(f, b, hi, limit=200)[0]
    return out / (out + quad(f, a, b, limit=200)[0])


def sample(n, a, reps, rng):
    """log x for the Lomax with index a and scale 1, accurate for tiny and huge a."""
    e = rng.exponential(size=(reps, n)) / a
    return e + np.log(-np.expm1(-e))


def statistics(z, a):
    """Wilks statistics for one sample: scale, index, and scale with the index known."""
    n = len(z)
    Y = lambda s: softplus(z - s).sum()
    Y0 = Y(0.0)
    prof = lambda s: -n * np.log(Y(s) / Y0) - (Y(s) - Y0) - n * s
    # Global search: the profile can have several peaks. At s = infinity it is the exponential fit.
    unit = 1 / min(1.0, n * a)
    grid = np.concatenate([unit * np.sinh(np.linspace(-5, 5, 121)), np.linspace(0, max(z.max(), 0) + 12, 120)])
    # Beyond the largest observation the exponential limit below takes over.
    grid = np.sort(grid[grid <= max(z.max(), 0) + 12])
    Yg = softplus(z[None, :] - grid[:, None]).sum(1)
    val = -n * np.log(Yg / Y0) - (Yg - Y0) - n * grid
    top = max(0.0, n * np.log(Y0) + Y0 - n * np.log(np.exp(z - z.max()).sum()) - n * z.max())
    for i in np.argsort(val)[-3:]:
        r = minimize_scalar(lambda s: -prof(s), bounds=(grid[max(i - 1, 0)], grid[min(i + 1, len(grid) - 1)]),
                            method="bounded", options={"xatol": 1e-9 * (1 + abs(grid[i]))})
        top = max(top, -r.fun)
    score = lambda s: (a + 1) * (1 / (1 + np.exp(np.clip(s - z, -700, 700)))).sum() - n
    lo, hi = -50.0 / min(a, 1), z.max() + np.log(n * (a + 1)) + 50
    s1 = brentq(score, lo, hi)
    known = -(a + 1) * (Y(s1) - Y0) - n * s1
    u = a * Y0 / n
    return 2 * top, 2 * n * (u - 1 - np.log(u)) + 2 * (top - known), 2 * known


def job(arg):
    n, a, reps, seed = arg
    z = sample(n, a, reps, np.random.default_rng(seed))
    D = np.array([statistics(row, a) for row in z])
    return [(D[:, 0] > CRIT1).mean(), (D[:, 0] > CRIT2).mean(), (D[:, 1] > CRIT1).mean(),
            (D[:, 2] > CRIT1).mean(), (D[:, 2] > CRIT2).mean()]


if __name__ == "__main__":
    rng = np.random.default_rng(20270101)
    worst = 0.0
    for a in (0.3, 1.0, 5.0):  # Lomax with known index: log-concave in log(scale)
        for n in (1, 2, 5):
            for _ in range(10):
                z = sample(n, a, 1, rng)[0]
                f = lambda t: -n * t - (a + 1) * softplus(z - t).sum()
                for c in (1.0, CRIT1, CRIT2):
                    p = conditional_tail(f, c, z.min() - 80 - 80 / a, z.max() + 80 + 80 / a)
                    worst = max(worst, p * np.exp(c / 2))
    print(f"known index: largest P(D>c | configuration) / exp(-c/2) = {worst:.3f} (bound 1)")
    assert worst <= 1 + 1e-6

    reps, rows = 4000, []
    for n in (20, 100, 300):
        rows += [(n, lam / n) for lam in (1e-3, 0.1, 0.5, 2, 10)] + [(n, a) for a in (1.0, 5.0, 50.0, 1e4)]
    parts = 4
    jobs = [(n, a, reps // parts, 1000 * i + j) for i, (n, a) in enumerate(rows) for j in range(parts)]
    with Pool(4) as pool:
        res = np.array(pool.map(job, jobs, chunksize=1)).reshape(len(rows), parts, 5).mean(1)
    print("standard error at 5 percent: .0035. Scale at 3.84, 5.99; index at 3.84; known-index scale at 3.84, 5.99")
    for (n, a), r in zip(rows, res):
        print(f"n={n:<4d} index={a:<9.3g} n*index={n * a:<9.3g}", " ".join(f"{x:.4f}" for x in r))
    for n in (20, 100, 300):
        print(f"n={n}: corner formula {np.exp(-CRIT1 * (n - 1) / 2 / n):.4f} {np.exp(-CRIT2 * (n - 1) / 2 / n):.4f}")
