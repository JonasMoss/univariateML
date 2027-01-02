"""Checks for recipe.md: nulls of functions of a location-scale family, with and without an endpoint, and the
tail probability of the inverse Gaussian. Full fits at n = 200, 95 percent points of D. Needs numpy and scipy; under a minute.

A null through the truth is a fixed curve, so it is tabulated once and the likelihood is maximized over the table.
"""
import numpy as np
from scipy.optimize import brentq
from scipy.special import gammaln
from scipy.stats import chi2, invgauss, norm

N, REPS = 200, 20000
rng = np.random.default_rng(181)


def q95(d):
    return np.quantile(d, .95)


def over(grid_loglik, pars, size):
    """Maximum over a table of parameters, for all samples."""
    best = np.full(size, -np.inf)
    for p in zip(*pars):
        best = np.maximum(best, grid_loglik(*p))
    return best


# ---- location-scale, regular: one truth up to the group ----
def normal():
    """Y normal; functions of (mu, sigma), each written as mu = curve(sigma) in units of the truth (0, 1)."""
    y = rng.standard_normal((REPS, N))
    m, v = y.mean(1), y.var(1)
    full = -N / 2 * np.log(v) - N / 2
    loglik = lambda mu, s: -N * np.log(s) - N * (v + (m - mu) ** 2) / (2 * s * s)
    s = np.exp(np.linspace(-.4, .4, 801))
    print('normal and lognormal (limit 3.84)')
    for z in (0., 2.33, 5., 50.):
        print(f'  quantile, or P(X > x0), {z:4.1f} SDs out: {q95(2 * (full - over(loglik, (z * (1 - s), s), REPS))):.2f}')
    for s0 in (.05, 1., 20.):
        print(f'  lognormal mean, true sdlog {s0:5.2f}: {q95(2 * (full - over(loglik, (s0 * (1 - s * s) / 2, s), REPS))):.2f}')
    print(f'  both parameters (limit 5.99): {q95(2 * (full - loglik(0., 1.))):.2f}')


def from_data(name, y, logf, full, curves, width=.3, pts=121):
    s = np.exp(np.linspace(-width, width, pts))
    loglik = lambda mu, a: logf((y - mu) / a).sum(1) - N * np.log(a)
    for label, mu in curves:
        print(f'  {name}, {label}: {q95(2 * (full - over(loglik, (mu(s), s), len(y)))):.2f}')


def laplace_weibull(reps=3000):
    y = rng.laplace(size=(reps, N))
    med = np.median(y, 1)
    full = -N * np.log(np.abs(y - med[:, None]).mean(1)) - N
    print('Laplace and Weibull (limit 3.84)')
    from_data('Laplace', y, lambda z: -np.abs(z), full, [(f'quantile at {z}', lambda s, z=z: z * (1 - s)) for z in (0., 4.)])
    # log of a Weibull: density exp(z - e^z). The full fit uses a Newton iteration for the scale.
    y = np.log(rng.standard_exponential((reps, N)))
    k = np.ones(reps)
    for _ in range(30):
        w = np.exp(k[:, None] * y)
        a, b, c = w.mean(1), (w * y).mean(1), (w * y * y).mean(1)
        k -= (b / a - 1 / k - y.mean(1)) / (c / a - (b / a) ** 2 + 1 / k ** 2)
    full = N * np.log(k) + k * y.sum(1) - N * np.log(np.exp(k[:, None] * y).mean(1)) - N
    mean = [(f'mean, true 1/shape {s0}', lambda s, s0=s0: (gammaln(1 + s0) - gammaln(1 + s0 * s)) / s0) for s0 in (.05, 1., 10.)]
    from_data('Weibull', y, lambda z: z - np.exp(z), full, mean)


# ---- one endpoint: shifted exponential on the log scale ----
def one_wall():
    """Z = a + E / rate with truth (0, 1). Power family: Z = -log X. Pareto: Z = log X."""
    low = rng.standard_exponential(REPS) / N
    gap = rng.gamma(N - 1, 1 / N, REPS)  # mean minus minimum
    full = -N * np.log(gap) - N
    r = np.exp(np.linspace(-.4, .4, 4001))
    loglik = lambda a, b: np.where(a <= low, N * np.log(b) - N * b * (low + gap - a), -np.inf)

    def null(a):
        """Curve a(r), monotone. The best point may sit on the wall a = low, so add that point for each sample."""
        best = over(loglik, (a, r), REPS)
        at = np.interp(low, a, r, left=np.nan, right=np.nan)
        wall = N * np.log(at) - N * at * gap
        return q95(2 * (full - np.fmax(best, np.where(np.isnan(at), -np.inf, wall))))

    print('one endpoint')
    print(f'  endpoint (limit 5.99): {q95(2 * (full - over(loglik, (0 * r, r), REPS))):.2f}   both (7.81): {q95(2 * (full - loglik(0., 1.))):.2f}')
    for b0, lim in ((1e-4, 5.99), (1.06 / np.sqrt(N), 6.06), (1., 3.84), (20., 3.84)):
        # mean = alpha b / (b + 1); in units with true shape one, a = b0 (log alpha0 - log alpha)
        print(f'  power family, mean, true shape {b0:.4f} (limit {lim}): {null(b0 * (np.log(r / (b0 * r + 1)) - np.log(1 / (b0 + 1)))):.2f}')
    for u, lim in ((1.06 / np.sqrt(N), 6.06), (2., 3.84)):
        print(f'  Pareto, P(X > x0) = {np.exp(-u):.2f} (limit {lim}): {null(u * (1 - 1 / r)):.2f}')


def two_walls():
    """Uniform on (0, 1): a = min, 1 - b = max. The null for a quantile is a segment, and the likelihood is 1/width."""
    u = rng.standard_exponential((REPS, 2)) / N
    a, b = u[:, 0], 1 - u[:, 1] * (1 - u[:, 0])
    print('uniform')
    for p in (.5, .2, .01):
        # lower end A <= a, upper end B >= b, (1 - p) A + p B = p: shortest interval
        A = np.minimum(a, (p - p * b) / (1 - p))
        width = (p - (1 - p) * A) / p - A
        print(f'  quantile {p:4.2f} (limit 5.99): {q95(2 * N * np.log(width / (b - a))):.2f}')
    print(f'  width, SD, or both ends (limit 9.49): {q95(-2 * N * np.log(b - a)):.2f}')


# ---- inverse Gaussian ----
def ig_limit(kappa, b, size=1000000):
    """Limit null delta = b (eta - kappa) on eta >= 0."""
    g = rng.standard_normal(size)
    r = 1 / rng.chisquare(1, size) if kappa == 0 else rng.wald(1 / kappa, 1, size)
    lin, curv = g * b + 1 - kappa * r, b * b + r
    xi = np.maximum(lin / curv, -kappa)
    return q95(g * g + (1 - kappa * r) ** 2 / r - 2 * lin * xi + curv * xi * xi)


def inverse_gaussian():
    print('inverse Gaussian, P(X > x0): limit by simulation with 10^6 draws, rows n shape/mean, columns slope b')
    bs = (.1, .3, .5, .7, 1, 1.5, 3, 10)
    print('        ' + ''.join(f'{b:6}' for b in bs))
    for kappa in (0, .01, .1, .5, 1, 3, 10):
        print(f'  {kappa:5} ' + ''.join(f'{ig_limit(kappa, b):6.2f}' for b in bs))
    # full fits: lambda0 = 1, mean n / kappa, x0 = n b^2 / pi
    for kappa, b in ((.01, 1.), (.01, .5), (1., 1.)):
        mu0, x0 = N / kappa, N * b * b / np.pi
        xbar = rng.wald(mu0, N, REPS)
        v = rng.chisquare(N - 1, REPS) / N
        full = -N / 2 * np.log(v) - N / 2
        logsf = lambda loglam, mu: invgauss.logsf(x0, mu / np.exp(loglam), scale=np.exp(loglam))
        target = logsf(0., mu0)
        eta = np.concatenate([np.linspace(1e-6, 3, 400), np.linspace(3, 12, 200)])
        lam = []
        for e in eta:
            f = lambda t: logsf(t, N / e) - target
            lam.append(np.exp(brentq(f, -3, 5)) if f(5) > 0 else np.nan)
        lam = np.array(lam)
        ok = (lam > .3) & (lam < 3)
        loglik = lambda e, l: N / 2 * np.log(l) - N * l / 2 * (v + xbar * (e / N - 1 / xbar) ** 2)
        print(f'  full fits, n shape/mean {kappa}, b {b}: {q95(2 * (full - over(loglik, (eta[ok], lam[ok]), REPS))):.2f} (limit {ig_limit(kappa, b):.2f})')


# ---- Gompertz, slow convergence ----
def gompertz_far(n, reps):
    """Size of 4.23 for P(X > x0) with truth Exp(1) and x0 -> infinity, where the null is b = 0, a <= 1. Full fits."""
    over = []
    for _ in range(reps // 500):
        x = rng.exponential(size=(500, n))
        s = x.mean(1)

        def parts(b):                                     # profile log-likelihood / n + 1, and its derivative in b
            e = np.exp(b[:, None] * x)
            A = (e - 1).mean(1) / b
            return b * s - np.log(A), s + 1 / b - (x * e).mean(1) / (b * A)

        lo, hi = np.full(500, 1e-6), np.full(500, 1 + 20 / np.sqrt(n))
        inner = parts(lo)[1] > 0
        for _ in range(40):
            mid = (lo + hi) / 2
            up = parts(mid)[1] > 0
            lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
        a = np.minimum(1, 1 / s)
        over.append(2 * n * (np.where(inner, parts(lo)[0], -np.log(s)) - np.log(a) + a * s - 1) > 4.2306)
    return np.mean(over)


def gompertz():
    sizes = [gompertz_far(50, 20000), gompertz_far(200, 20000), gompertz_far(3000, 6000)]
    print('gompertz, P(X > x0) with x0 large: size of 4.23 at n = 50, 200, 3000:', np.round(sizes, 4))


if __name__ == '__main__':
    print(f'n = {N}; standard error about .05, and .15 for Laplace and Weibull')
    normal()
    laplace_weibull()
    one_wall()
    two_walls()
    inverse_gaussian()
    gompertz()
