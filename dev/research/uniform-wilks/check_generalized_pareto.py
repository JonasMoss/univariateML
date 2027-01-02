"""Checks for generalized-pareto.md: limit laws, the Hellinger bound of Lemma 1 and full fits over xi >= -1.

Under a minute on four cores.
"""
from multiprocessing import Pool
import warnings

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, minimize
from scipy.stats import chi2, norm

warnings.filterwarnings("ignore", category=RuntimeWarning)
CUTS = (3.841, 5.991, 7.045)
P = 0.99  # the quantile of interest
NAMES = ("xi", "sigma", "endpoint", "mean", "quantile", "both")


def golden(f, lo, hi, it=30):
    r = (5**0.5 - 1) / 2
    c, d = hi - r * (hi - lo), lo + r * (hi - lo)
    fc, fd = f(c), f(d)
    for _ in range(it):
        L = fc >= fd
        hi, lo = np.where(L, d, hi), np.where(L, lo, c)
        p = np.where(L, hi - r * (hi - lo), lo + r * (hi - lo))
        fp = f(p)
        fc, fd, c, d = np.where(L, fp, fd), np.where(L, fc, fp), np.where(L, p, d), np.where(L, c, p)
    return np.fmax(fc, fd)


def gridmax(f, G, top=2):
    """Largest value of f for each sample: a grid (points x samples), then the highest local peaks refined."""
    V = np.nan_to_num(np.array([f(g) for g in G]), nan=-np.inf, neginf=-np.inf)
    R, best = np.arange(G.shape[1]), V.max(0)
    Q = np.pad(V, ((1, 1), (0, 0)), constant_values=-np.inf)
    loc = np.where((V >= Q[:-2]) & (V >= Q[2:]), V, -np.inf)
    for _ in range(top):
        i = loc.argmax(0)
        loc[i, R] = -np.inf
        best = np.fmax(best, golden(f, G[np.maximum(i - 1, 0), R], G[np.minimum(i + 1, len(G) - 1), R]))
    return best


def draws(n, xi, reps, rng):
    """Sorted samples with sigma = 1, and their distances to the largest observation without cancellation."""
    e = np.sort(rng.exponential(size=(reps, n)), 1)
    if xi < 0:
        y = np.exp(xi * e)
        return np.expm1(xi * e) / xi, (y - y[:, -1:]) / -xi
    x = np.expm1(xi * e) / xi if xi > 0 else e
    return x, x[:, -1:] - x


def qfun(k):
    L = -np.log1p(-P)
    return np.where(np.abs(k) < 1e-9, L, np.expm1(k * L) / np.where(k == 0, 1, k))


def statistics(x, gap, xi0):
    """Wilks statistics at the truth (sigma, xi) = (1, xi0). All maxima are global and over xi >= -1."""
    reps, n = x.shape
    M = x[:, -1]
    v, g, lM = x / M[:, None], gap / M[:, None], np.log(M)

    def profile(t, floor=-1.0):
        """Maximum over sigma at fixed b = xi M / sigma = exp(t) - 1, with xi >= floor."""
        b = np.expm1(t)
        m = np.where((b < 0)[:, None], np.log(g + v * np.exp(np.minimum(t, 0))[:, None]),
                     np.log1p(np.maximum(b, 0)[:, None] * v)).mean(1)
        k = np.maximum(m, floor)
        return np.where(np.abs(b) < 1e-5, n * (-np.log(v.mean(1)) - lM - 1), n * (-np.log(k / b) - lM - (1 + k) * m / k))

    def loglik(xi, sig, excess=None):
        """excess: endpoint minus the largest observation, when it is known more accurately."""
        xi, sig = np.broadcast_to(xi, M.shape), np.broadcast_to(sig, M.shape)
        neg = xi < 0
        th = np.where(neg, -sig / np.where(neg, xi, 1), 1.0)
        ee = th - M if excess is None else excess
        a = np.where(neg[:, None], np.log((gap + ee[:, None]) / th[:, None]), np.log1p((xi / sig)[:, None] * x))
        m = np.where(np.abs(xi) < 1e-7, (x / sig[:, None]).mean(1), a.mean(1) / xi)
        out = np.where(neg & ~(ee > 0), -np.inf, n * (-np.log(sig) - (1 + xi) * m))
        out = np.where(xi == -1, np.where(ee >= -1e-15 * M, -n * np.log(sig), -np.inf), out)
        return np.nan_to_num(out, nan=-np.inf, neginf=-np.inf)

    rep = lambda w: np.repeat(np.asarray(w, float)[:, None], reps, 1)
    tg = np.r_[np.arange(-36, -6, 1.0), np.arange(-6, 6, 0.2), np.arange(6, 40, 1.0)]
    full = np.fmax(gridmax(profile, rep(tg), 3), -n * lM)
    shape = np.full(reps, float(xi0))
    D = {"both": full - loglik(shape, 1.0)}
    if xi0 == -1:
        N = -n * lM
    elif xi0 < 0:
        N = gridmax(lambda w: loglik(shape, -xi0 * M * (1 + np.exp(w)), M * np.exp(w)), rep(np.arange(-36, 8, 0.5)))
    else:
        N = gridmax(lambda w: loglik(shape, np.exp(w)), rep(np.arange(-5, 5, 0.25)))
    D["xi"] = full - N
    if xi0 < 0:
        m = np.log((gap + (-1 / xi0 - M)[:, None]) * -xi0).mean(1)
        a = np.maximum(1, -1 / m)
        D["endpoint"] = full - n * (np.log(a) + np.log(-xi0) + (a - 1) * m)
    else:  # infinite endpoint: the null is xi >= 0
        D["endpoint"] = full - gridmax(profile, rep(np.r_[0, np.geomspace(1e-3, 40, 60)]))
    # Null curves by the shape. They start at xi = -1 or where the endpoint meets the largest observation.
    step = np.r_[0, np.geomspace(1e-8, 1e2, 120)][:, None]
    D["sigma"] = full - gridmax(lambda k: loglik(k, 1.0), np.maximum(-1, -1 / M) + step)
    m0 = 1 / (1 - xi0)
    G = -1 / np.maximum(M / m0 - 1, 1) + step
    D["mean"] = full - gridmax(lambda k: loglik(k, m0 * (1 - k)), np.where(G < 1, G, 1 - 1e-9))
    q0 = qfun(np.array(float(xi0)))
    left = np.where(M > q0, np.maximum(-1, np.log1p(-np.minimum(q0 / M, 1)) / -np.log1p(-P)), -1.0)
    D["quantile"] = full - gridmax(lambda k: loglik(k, q0 / qfun(k)), left + step)
    return {k: 2 * d for k, d in D.items()}, full


def job(arg):
    n, xi, reps, seed = arg
    D, _ = statistics(*draws(n, xi, reps, np.random.default_rng([seed, n])), xi)
    return np.array([D[k] for k in NAMES])


def corner(arg):
    """Uniform truth at large n, by separate code. There D_sigma equals the joint statistic."""
    n, reps, seed = arg
    rng, out = np.random.default_rng([seed, n]), []
    for _ in range(reps // 50):
        y = np.sort(rng.uniform(size=(50, n)), 1)
        y1, s = y[:, 0], np.log(y).mean(1)

        def f(w):
            e = y1 * np.exp(w)
            m = np.log((y - y1[:, None] + e[:, None]) / (1 - y1 + e)[:, None]).mean(1)
            a = np.maximum(1, -1 / m)
            return n * (np.log(a / (1 - y1 + e)) + (a - 1) * m)

        full = np.maximum(gridmax(f, np.repeat(np.linspace(-9, 3, 25)[:, None], 50, 1), 1), -n * np.log1p(-y1))
        a = np.maximum(1, -1 / s)
        out.append([2 * full, 2 * (full - n * (np.log(a) + (a - 1) * s))])
    return np.concatenate(out, 1)


def oblique(kappa):
    """Largest 95 percent point over alpha0 of the limit near the uniform with null t = kappa * alpha."""
    z, y = np.linspace(-7, 7, 701)[:, None], np.linspace(0.01, 18.01, 901)[None, :]
    W = (norm.pdf(z) * np.exp(-y)).ravel()
    W /= W.sum()
    out = []
    for a0 in (0, 0.03, 0.1, 0.3, 1, 3, 10):
        al = np.maximum(z - kappa, np.maximum(-a0, -y / kappa))
        D = (2 * y + np.where(z >= -a0, z * z, -2 * a0 * z - a0 * a0) - 2 * al * (z - kappa) + al * al).ravel()
        o = np.argsort(D)
        out.append((D[o][np.searchsorted(np.cumsum(W[o]), 0.95)], a0))
    return max(out)


def hellinger_ratio(a0, a, t):
    """H^2 / {(a - a0)^2 + omega(t)} for endpoints 1 and 1 + t."""
    lo, th = max(0, -t), 1 + t
    h = lambda w: np.sqrt(a0 * (lo + w) ** (a0 - 1) * a / th * ((lo + w + t) / th) ** (a - 1)) * w
    bc = quad(lambda u: h(np.exp(u)), -60, np.log(1 - lo), limit=300, points=[np.log(abs(t))])[0]
    t = abs(t)
    return (2 - 2 * bc) / ((a - a0) ** 2 + t**a0 + t * t * quad(lambda y: y ** (a0 - 3), t, 1)[0])


def brute(seed):
    """Plain two-parameter Nelder-Mead from several starts, separate from the profile code."""
    worst = 0.0
    for xi0 in (-1.0, -0.8, -0.3, 0.7):
        x, gap = draws(15, xi0, 2, np.random.default_rng(seed))
        for row, top in zip(x, statistics(x, gap, xi0)[1]):
            def nll(p):
                xi, sig = p[1], np.exp(p[0])
                z = 1 + xi * row / sig
                if xi < -1 or z.min() <= 0:
                    return 1e10
                return 15 * p[0] + (np.sum(row) / sig if abs(xi) < 1e-9 else (1 + 1 / xi) * np.log(z).sum())
            fits = [-minimize(nll, (np.log(s * row.max()), k), method="Nelder-Mead",
                              options={"xatol": 1e-8, "fatol": 1e-10, "maxiter": 3000}).fun
                    for s, k in ((1.02, -0.99), (0.7, -0.6), (0.5, -0.2), (0.3, 0.2), (0.1, 1.0))]
            worst = max(worst, abs(max(fits + [-15 * np.log(row.max())]) - top))
    return worst


if __name__ == "__main__":
    mix = lambda c: 0.5 * chi2.sf(c, 2) + 0.5 * chi2.sf(c, 3)
    mono = lambda c: 0.5 * (chi2.sf(c, 3) + chi2.sf(c, 2) + chi2.sf(c, 1) * chi2.cdf(c, 2))
    print(f"half chi2_2 + half chi2_3: 95% point {brentq(lambda c: mix(c) - .05, 5, 9):.3f}, "
          f"size of 3.84 {mix(CUTS[0]):.4f}, of 5.99 {mix(CUTS[1]):.4f}")
    print(f"monotone curves: 95% point of the bound {brentq(lambda c: mono(c) - .05, 5, 9):.3f}")
    ratios = [hellinger_ratio(a0, a0 + r * t ** min(a0 / 2, 1), sg * t) for a0 in (1, 1.05, 1.3, 1.7, 1.95, 2, 2.05, 2.5, 3)
              for t in (1e-5, 1e-3, 0.03) for r in (-2, -0.5, -0.1, 0, 0.1, 0.5, 2) for sg in (1, -1)
              if 1 <= a0 + r * t ** min(a0 / 2, 1) <= a0 + 0.4]
    print(f"Lemma 1, H^2 / (u^2 + omega) over {len(ratios)} cases: {min(ratios):.4f} to {max(ratios):.3f}")
    assert min(ratios) > 0.005

    cells = [(n, xi) for n in (20, 200) for xi in (-1.0, -1 + 1 / n, -0.9, -0.75, -0.5, 0.0, 0.5)]
    with Pool(4) as pool:
        r1 = pool.map_async(job, [(n, xi, 500, 100 * i + j) for i, (n, xi) in enumerate(cells) for j in range(4)], chunksize=1)
        r2 = pool.map_async(corner, [(10000, 250, j) for j in range(8)], chunksize=1)
        r3 = pool.map_async(brute, range(4), chunksize=1)
        r4 = pool.map_async(oblique, (0.1, 0.5, 1, 2, 3, 10, 100), chunksize=1)
        R, C, B, O = r1.get(), np.concatenate(r2.get(), 1), max(r3.get()), r4.get()
    print(f"largest gap between the profile search and direct fits: {B:.1e}")
    assert B < 1e-5
    print("monotone null near the uniform, kappa = .1 .5 1 2 3 10 100: largest 95% point (at alpha0)",
          ", ".join(f"{q:.2f} ({a:g})" for q, a in O))
    print(f"uniform truth, n=10000, 2000 samples: sigma {' '.join(f'{100 * (C[0] > c).mean():.1f}' for c in CUTS)};"
          f" endpoint {' '.join(f'{100 * (C[1] > c).mean():.1f}' for c in CUTS)}")
    print("size in percent of 3.84, 5.99, 7.05, 2000 samples:", ", ".join(NAMES))
    for i, (n, xi) in enumerate(cells):
        D = np.concatenate(R[4 * i:4 * i + 4], 1)
        assert D.min() > -1e-4, (n, xi, D.min(1))
        print(f"n={n:<4d} xi={xi:<6.4g}", " | ".join(" ".join(f"{100 * (d > c).mean():4.1f}" for c in CUTS) for d in D))
