"""Checks for finiteness.md: when the cutoff of a Wilks set is finite, and when not.

1. The three inequalities behind Theorem (finiteness), on random discrete densities.
2. Information per unit of scale, bounded below over all shapes, for the four families of the corollary.
3. Zero-modified negative binomial: the size of a fixed cutoff does not go below 1/e.
4. Negative binomial without the extra zero mass, in the same corner: nothing happens.
5. Contaminated normal with unbounded mean: the quantiles drift upward with n.
6. Student t with df >= 1: quantiles of the statistic for all three parameters.
About a minute on one core.
"""
import numpy as np
from scipy.optimize import minimize
from scipy.special import gammaln, log_ndtr, ndtr


def inequalities(reps=20000):
    """Worst left/right ratio of (A), (B) and (C); each must be at most 1."""
    rng = np.random.default_rng(1)
    worst = np.zeros(3)
    for _ in range(reps):
        cells = rng.integers(2, 8)
        spread = rng.choice([0.1, 1, 5, 20])
        p0, p = rng.dirichlet(np.ones(cells)), np.exp(spread * rng.normal(size=cells))
        p = p / p.sum() * rng.choice([1, 0.5])
        levels = rng.integers(1, 6)
        gaps = np.exp(spread * rng.normal(size=(levels + 1, cells)) - 3) * rng.choice([0, 1, 1], size=(levels + 1, cells))
        U = p + np.cumsum(gaps, 0)[::-1]  # decreasing upper bounds U_0 >= ... >= U_K >= p
        lam, M = rng.uniform(0.05, 0.95), rng.uniform(1, 12)
        V = np.maximum(np.maximum(U, U[0] / np.e), np.exp(-M) * p0)
        w = V[0] ** lam * p0 ** (1 - lam)
        Z = w.sum()
        D = np.log(V[:-1] / V[1:])
        R = (V[-1] ** lam * p0 ** (1 - lam)).sum()
        worst[0] = max(worst[0], Z * np.exp(-lam * (D @ w).sum() / Z) / R)
        h2 = ((np.sqrt(U[:-1]) - np.sqrt(U[1:])) ** 2).sum(1)
        ok = h2 > 1e-12
        if ok.any():
            worst[1] = max(worst[1], ((D**2 @ w)[ok] / Z / (4 * np.exp(1 + M) * h2[ok])).max())
        bound = (p**lam * p0 ** (1 - lam)).sum()
        bound += 2 * np.exp(-lam * M) / (1 - np.exp(-M / 2)) ** 2 * ((np.sqrt(p) - np.sqrt(p0)) ** 2).sum()
        bound += np.exp(M) / (1 - np.exp(-0.5)) ** 2 * ((np.sqrt(U[0]) - np.sqrt(p)) ** 2).sum()
        bound += np.exp(M) * (U[-1] - p).sum()
        worst[2] = max(worst[2], R / bound)
    return worst


# Log densities g(x; shape) used in the corollary, each in coordinates where the information stays regular.
def log_gamma_law(x, q):  # transformed gamma on the log scale, q = k^(-1/2), q = 0 is the normal
    if q < 1e-6:
        return -x * x / 2 - np.log(2 * np.pi) / 2
    k = q**-2
    return np.log(q) + k * np.log(k) - gammaln(k) + k * (-q * x - np.exp(-q * x))


def burr_law(y, d):  # Burr on the log scale, d = 1/k, d = 0 is the log of a Weibull
    return y - np.exp(y) if d < 1e-9 else y - (1 / d + 1) * np.logaddexp(0, y + np.log(d))


def emg_law(x, kappa):  # mean 0, variance 1, third cumulant 2 kappa
    t = np.cbrt(kappa)
    if t < 0.02:  # normal with its first Edgeworth term
        return -x * x / 2 - np.log(2 * np.pi) / 2 + np.log1p(np.clip(kappa * (x**3 - 3 * x) / 3, -0.9, None))
    s = np.sqrt(1 - t * t)
    z = x + t
    return -np.log(t) + s * s / (2 * t * t) - z / t + log_ndtr(z / s - s / t)


def t_law(x, d):  # d = 1/df
    if d < 1e-7:
        return -x * x / 2 - np.log(2 * np.pi) / 2
    v = 1 / d
    return gammaln((v + 1) / 2) - gammaln(v / 2) - np.log(v * np.pi) / 2 - (v + 1) / 2 * np.log1p(x * x / v)


def information(law, shapes, grid, step):
    """Smallest eigenvalue of 4 int (grad sqrt p)(grad sqrt p)' for location, log scale and shape."""
    out = []
    for eta in shapes:
        root = lambda m, ls, e: np.exp((law((grid - m) * np.exp(-ls), e) - ls) / 2)
        h = 1e-3
        g = [(root(h, 0, eta) - root(-h, 0, eta)) / (2 * h), (root(0, h, eta) - root(0, -h, eta)) / (2 * h)]
        g.append((root(0, 0, eta + step) - root(0, 0, max(eta - step, 0))) / (eta + step - max(eta - step, 0)))
        g = np.array(g)
        info = 4 * np.trapezoid(g[:, None] * g[None], grid, axis=-1)
        out.append(np.linalg.eigvalsh(info)[0])
    return np.array(out)


SIZES = np.exp(np.linspace(np.log(1e-3), np.log(1e9), 160))


def positive_nb(x, r, logq, logp):
    """Log probability of x >= 1 under the zero-truncated negative binomial."""
    a = -r * logp  # log(1/p^r - 1) without overflow
    return gammaln(r + x) - gammaln(r) - gammaln(x + 1) + x * logq - a - np.log(-np.expm1(-a))


def truncated_loglik(x, r, mean_steps=70):
    """Maximum over p of the zero-truncated log-likelihood at size r. The mean increases with 1/p."""
    xbar, k = x.mean(), len(x)
    if xbar <= 1 + 1e-12:
        return 0.0
    lo, hi = np.log(1e-14), np.log(1e14)  # log of the odds q/p
    for _ in range(mean_steps):
        mid = (lo + hi) / 2
        odds = np.exp(mid)
        mean = r * odds / -np.expm1(-r * np.log1p(odds))
        lo, hi = (mid, hi) if mean < xbar else (lo, mid)
    odds = np.exp((lo + hi) / 2)
    logp = -np.log1p(odds)
    return positive_nb(x, r, np.log(odds) + logp, logp).sum()


def zero_modified(job):
    """Statistics for the size and for the success probability. Truth: size 1, parent mean m,
    n * P(X > 0) = 1. The zero mass is free, so it has the same fitted value in both maxima and cancels."""
    n, m, reps, seed = job
    rng = np.random.default_rng(seed)
    size, prob = [], []
    p0 = 1 / (1 + m)
    for k in rng.binomial(n, 1 / n, size=reps):
        if k == 0:
            size.append(0.0), prob.append(0.0)
            continue
        x = rng.geometric(p0, size=k).astype(float)
        prof = np.array([truncated_loglik(x, r, 50) for r in SIZES[::4]])
        full = prof.max()
        size.append(2 * max(0, full - truncated_loglik(x, 1.0)))
        fixed = positive_nb(x[:, None], SIZES[None], np.log1p(-p0), np.log(p0)).sum(0).max()
        prob.append(2 * max(0, full - fixed))
    size, prob = np.array(size), np.array(prob)
    share = lambda d: np.round([np.mean(d > c) for c in (3.84, 7.38, 12)], 3)
    return (n, m), share(size), share(prob)


def direct_zero_modified(reps=40, n=200, m=1000):
    """Independent check: all of (zero mass, size, p) by a general optimizer on the n observations."""
    rng, gap = np.random.default_rng(5), 0.0
    for _ in range(reps):
        x = np.where(rng.random(n) < 1.5 / n, rng.geometric(1 / (1 + m), size=n), 0).astype(float)
        pos, k = x[x > 0], (x > 0).sum()
        if k == 0:
            continue

        def nll(v, r=None):
            w = 1 / (1 + np.exp(-v[0]))
            r = np.exp(min(v[2], 20)) if r is None else r  # gammaln cancels beyond
            logp, logq = -np.logaddexp(0, v[1]), -np.logaddexp(0, -v[1])
            return -((n - k) * np.log1p(-w) + k * np.log(w) + positive_nb(pos, r, logq, logp).sum())

        opts = dict(method="Nelder-Mead", options=dict(maxiter=6000, maxfev=6000, xatol=1e-9, fatol=1e-9))
        centre = np.log(pos.mean())
        full = min(minimize(nll, [np.log(k / n), centre - np.log(r), np.log(r)], **opts).fun for r in (0.3, 3, 100, 1e6))
        null = minimize(lambda v: nll(v, 1.0), [np.log(k / n), centre], **opts).fun
        prof = max(truncated_loglik(pos, r) for r in SIZES)
        gap = max(gap, abs((null - full) - (prof - truncated_loglik(pos, 1.0))))
    return gap


def plain_nb(job):
    """Mean of the ordinary negative binomial, size r0 with n r0 log(1/p0) = mu positive counts expected."""
    n, mu, p0, reps, seed = job
    rng = np.random.default_rng(seed)
    r0 = mu / (n * -np.log(p0))
    mean0, stat = r0 * (1 - p0) / p0, []
    r = np.exp(np.linspace(np.log(r0) - 9, np.log(r0) + 16, 500))
    for _ in range(reps):
        x = rng.negative_binomial(r0, p0, size=n)
        x = x[x > 0].astype(float)
        if len(x) == 0:
            stat.append(0.0)  # size zero fits every mean perfectly
            continue
        base = (gammaln(r[:, None] + x) - gammaln(r)[:, None]).sum(1)

        def loglik(mean):
            return base - (n * r + x.sum()) * np.log1p(mean / r) + x.sum() * np.log(mean / r)

        stat.append(2 * (loglik(x.sum() / n).max() - loglik(mean0).max()))
    return (n, mu, p0), np.mean(np.array(stat) > 3.84), np.quantile(stat, 0.95)


def cells(t, edges):
    """Probabilities of the cells under N(t, 1), from the nearer tail."""
    a, b = edges[:-1] - np.asarray(t)[..., None], edges[1:] - np.asarray(t)[..., None]
    return np.where(a > 0, ndtr(-a) - ndtr(-b), ndtr(b) - ndtr(a))


def contaminated(job):
    """Statistic for (1 - e) N(0,1) + e N(t,1) at the standard normal, data grouped in cells of width .01."""
    n, reps, seed = job
    rng = np.random.default_rng(seed)
    edges = np.arange(-9, 9.005, 0.01)
    base = cells(0.0, edges)
    top = np.sqrt(2 * np.log(n)) + 1.5
    t = np.arange(-top, top + 0.01, 0.08)
    t = t[np.abs(t) > 0.01]
    lr = cells(t, edges) / base - 1
    out = []
    for _ in range(reps):
        c = rng.multinomial(n, base / base.sum())
        keep = c > 0
        g, c = lr[:, keep], c[keep]
        lo, hi = np.full(len(t), -40.0), np.zeros(len(t))  # log e; the likelihood is concave in e
        for _ in range(36):
            m = (lo + hi) / 2
            up = ((g * c) / (1 + np.exp(m)[:, None] * g)).sum(1) > 0
            lo, hi = np.where(up, m, lo), np.where(up, hi, m)
        out.append(2 * max(0, (c * np.log1p(np.exp(lo)[:, None] * g)).sum(1).max()))
    return n, np.quantile(out, [0.5, 0.9, 0.95])


def student(job):
    """Statistic for location, scale and df together, df in [1, inf]."""
    n, d0, reps, seed = job
    rng, out = np.random.default_rng(seed), []
    for _ in range(reps):
        x = rng.normal(size=n) if d0 == 0 else rng.standard_t(1 / d0, size=n)
        nll = lambda v: -(t_law((x - v[0]) * np.exp(-v[1]), v[2]) - v[1]).sum()
        mid, lsc = np.median(x), np.log(np.subtract(*np.quantile(x, [0.75, 0.25])) / 1.35)
        best = min(
            minimize(nll, [mid, lsc, d], method="L-BFGS-B", bounds=[(None, None), (None, None), (0, 1)]).fun
            for d in (0.05, 0.6)
        )
        best = min(best, nll([0, 0, d0]), nll([x.mean(), np.log(x.std()), 0]))
        out.append(2 * (nll([0, 0, d0]) - best))
    return (n, d0), np.quantile(out, 0.95), np.mean(np.array(out) > 12)


def main():
    print("1. worst ratios (at most 1):", np.round(inequalities(), 4))
    x = np.linspace(-60, 60, 240001)
    shapes = np.array([0, 0.01, 0.05, 0.1, 0.3, 1, 2, 3])
    print("2. smallest information eigenvalue")
    print("   transformed gamma, q =", shapes, np.round(information(log_gamma_law, shapes, x, 1e-3), 3))
    print("   Burr, 1/k =", shapes, np.round(information(burr_law, shapes, x, 1e-4), 3))
    kap = np.array([1e-3, 0.01, 0.1, 0.3, 0.6, 0.8])
    print("   ex-Gaussian, kappa =", kap, np.round(information(emg_law, kap, np.linspace(-30, 60, 180001), 2e-4), 3))
    wide = np.sinh(np.linspace(-12, 12, 200001))
    df = np.array([0, 0.01, 0.1, 0.3, 0.6, 1])
    print("   Student t, 1/df =", df, np.round(information(t_law, df, wide, 1e-4), 4))
    print("3. direct fits against the profile, largest gap:", direct_zero_modified())
    print("   n, parent mean | size: P(D > 3.84, 7.38, 12) | p: the same")
    truths = [(100, 30), (100, 1e3), (100, 1e6), (10000, 1e3), (10000, 1e6)]
    for i, (n, m) in enumerate(truths):
        print("  ", *zero_modified((n, m, 800, 10 + i)))
    print("4. n, expected positives, p0 | size of 3.84 and 95% quantile for the mean")
    for mu, p in ((1, 1e-2), (1, 1e-6), (5, 1e-2), (5, 1e-6)):
        print("  ", *plain_nb((3000, mu, p, 1000, 40)))
    print("5. n, quantiles .5 .9 .95")
    for k in (2, 4, 6, 9):
        print("  ", *contaminated((10**k, 600, 60 + k)))
    print("6. n, 1/df | 95% quantile, P(D > 12)")
    for d in (0, 0.1, 0.5, 1):
        print("  ", *student((50, d, 300, 80)))


if __name__ == "__main__":
    main()
