"""Numerical checks for location.md and lomax.md: the log-concave location bound and full Lomax fits.

About a minute on four cores. With the argument functions: quantiles, the mean and a tail probability
(add a sample count to change it; 3000 takes two minutes). With the argument poisson: Theorem 28's limit for bounded n * index.
"""
import sys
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


def loglik(z, a, s):
    """Log-likelihood of (log x) at vectors of indices a and log scales s."""
    return len(z) * (np.log(a) - s) - (a + 1) * softplus(z[None] - s[:, None]).sum(1)


def best_on(z, curve, lo, hi):
    """Maximum of the likelihood on a curve u -> (a, s): a grid, then the three best cells refined."""
    u = np.linspace(lo, hi, 241)
    v = loglik(z, *curve(u))
    top = v.max()
    for i in np.argsort(v)[-3:]:
        l, h = u[max(i - 1, 0)], u[min(i + 1, 240)]
        for _ in range(3):
            w = np.linspace(l, h, 25)
            f = loglik(z, *curve(w))
            j = f.argmax()
            top, l, h = max(top, f[j]), w[max(j - 1, 0)], w[min(j + 1, 24)]
    return top


def function_job(arg):
    """D for the median, the 99% quantile, both parameters, and P(X > x0) in the corner or the mean otherwise."""
    n, a0, reps, seed = arg
    out = []
    for z in sample(n, a0, reps, np.random.default_rng(seed)):
        Y0 = softplus(z).sum()
        full = statistics(z, a0)[0] / 2 + n * np.log(n / Y0) - (n / Y0 + 1) * Y0
        nulls = []
        for p in (0.5, 0.99):                             # log scale as a function of the index, quantile held
            t = -np.log1p(-p)
            logq = lambda a: t / a + np.log(-np.expm1(-t / a))
            nulls.append(best_on(z, lambda u: (a0 * np.exp(u), logq(a0) - logq(a0 * np.exp(u))), -3, 8 if a0 >= 1 else 3))
        nulls.append(loglik(z, np.array([a0]), np.zeros(1))[0])
        if a0 < 0.1:                                      # a (log x0 - s) held, with slope tau = 1
            u0 = 1 / (a0 * np.sqrt(n))
            nulls.append(best_on(z, lambda u: (a0 * np.exp(u), -u0 * np.expm1(-u)), -1, 1))
        elif a0 > 1:
            nulls.append(best_on(z, lambda u: (1 + (a0 - 1) * np.exp(u), u), -12, 10))
        else:                                             # infinite mean: the null is a <= 1
            nulls.append(best_on(z, lambda u: (np.minimum(n / softplus(z[None] - u[:, None]).sum(1), 1), u), -4, 4))
        out.append(full - np.array(nulls))
    return 2 * np.array(out)


def functions(n=200, reps=600, parts=4):
    rows = [0.01 / n, 1 / n, 1.0, 1.02, 1.2, 2.0, 10.0, 40.0]
    with Pool(4) as pool:
        res = pool.map(function_job, [(n, a, reps // parts * (4 if a < 0.001 else 1), 100 * i + j)
                                      for i, a in enumerate(rows) for j in range(parts)], chunksize=1)
    print("95 percent points: median, 99% quantile, both parameters, then P(X > x0) if the index is below .1, else the mean")
    for i, a in enumerate(rows):
        D = np.concatenate(res[parts * i:parts * (i + 1)])
        print(f"index={a:<8.3g} {len(D)} samples", " ".join(f"{q:.2f}" for q in np.quantile(D, 0.95, axis=0)), f"min {D.min():.1e}")
        assert D.min() > -1e-3


def concave_max(f, lo, hi, steps=70):
    """Maxima of a batch of concave functions by ternary search."""
    for _ in range(steps):
        a, b = lo + (hi - lo) / 3, hi - (hi - lo) / 3
        left = f(a) > f(b)
        lo, hi = np.where(left, lo, a), np.where(left, b, hi)
    return f((lo + hi) / 2)


def poisson_job(arg):
    """Limit statistics for n * index = lam: the point null, and the nulls x = (tau / lam) delta."""
    lam, taus, reps, seed = arg
    rng = np.random.default_rng(seed)
    top = 30 + 40 / lam                                   # points of intensity lam / (1 + exp(-z)) up to top
    mass = softplus(top)
    counts = rng.poisson(lam * mass, reps)
    e = mass * rng.random((reps, counts.max()))
    z = e + np.log(-np.expm1(-e))                         # inverse of softplus
    z[np.arange(z.shape[1]) >= counts[:, None]] = np.inf  # padding: no contribution
    base = softplus(-z).sum(1)
    limit = lambda x: lam * x - softplus(x[:, None] - z).sum(1) + base
    G = rng.standard_normal(reps)
    full = G ** 2 / 2 + concave_max(limit, np.full(reps, -40 - 10 / lam), np.full(reps, top))
    out = [full]
    for tau in taus:
        line = lambda d: G * d - d ** 2 / 2 + limit(tau / lam * d)
        out.append(full - concave_max(line, np.full(reps, -12.0), np.full(reps, 12.0)))
    return 2 * np.array(out).T


def poisson(reps=8000, parts=8, taus=(0.3, 1.0, 1.5)):
    lams = (0.01, 0.1, 0.5, 1.0, 3.0)
    with Pool(4) as pool:
        res = pool.map(poisson_job, [(lam, taus, reps // parts, 100 * i + j)
                                     for i, lam in enumerate(lams) for j in range(parts)], chunksize=1)
    print(f"limits, {reps} draws: size of 5.99 for both parameters, then of 6.06 for the lines tau = {taus}")
    for i, lam in enumerate(lams):
        D = np.concatenate(res[parts * i:parts * (i + 1)])
        size = (D[:, 1:] > 6.06).mean(0)
        print(f"n*index={lam:<5g}", f"{(D[:, 0] > CRIT2).mean():.4f}", " ".join(f"{x:.4f}" for x in size))
        assert D.min() > -1e-6 and size.max() < 0.05 + 4 * np.sqrt(0.0475 / reps)


if __name__ == "__main__":
    if sys.argv[1:] == ["functions"]:
        functions()
        sys.exit()
    if sys.argv[1:2] == ["functions"]:
        functions(reps=int(sys.argv[2]))
        sys.exit()
    if sys.argv[1:] == ["poisson"]:
        poisson()
        sys.exit()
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
