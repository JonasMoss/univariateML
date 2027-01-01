"""Numerical checks for gamma.md: exact laws, inequalities and full two-parameter fits."""
import numpy as np
from scipy.special import digamma, gammainc, gammaincc, gammaln, lambertw, polygamma
from scipy.stats import chi2

rng = np.random.default_rng(20270101)
CRIT1, CRIT2 = chi2.ppf(0.95, 1), chi2.ppf(0.95, 2)
h = lambda logr: np.expm1(logr) - logr
k = lambda a: np.log(a) - digamma(a)
m = lambda a: a * a * polygamma(1, a) - a


def tail(c, lam):
    """Exact P(D_lam > c), with D_lam = 2 lam h(r) and lam r ~ Gamma(lam)."""
    s = c / (2 * lam)
    if s > 500:  # the lower root underflows
        b = s
        for _ in range(20):
            b = 1 + s + np.log(b)
        return np.exp(lam * (np.log(lam) - 1 - s) - gammaln(lam + 1)) + gammaincc(lam, lam * b)
    z = -np.exp(-1 - s)
    return gammainc(lam, -lam * lambertw(z, 0).real) + gammaincc(lam, -lam * lambertw(z, -1).real)


def solve(f, target, lo=-60.0, hi=60.0):
    """Root in log(alpha) of a decreasing function, by bisection."""
    lo, hi = np.full_like(target, lo), np.full_like(target, hi)
    for _ in range(70):
        mid = (lo + hi) / 2
        up = f(np.exp(mid)) > target
        lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
    return np.exp((lo + hi) / 2)


def statistics(n, a, reps):
    """Wilks statistics for the mean, scale and shape, and the fitted shape."""
    logx = np.log(rng.gamma(a + 1, size=(reps, n))) + np.log(rng.random((reps, n))) / a
    top = logx.max(1, keepdims=True)
    logmean = top[:, 0] + np.log(np.exp(logx - top).mean(1))
    W = logmean - logx.mean(1)
    P = lambda al: n * (al * np.log(al) - al - gammaln(al) - al * W)
    hat = solve(k, W)
    H = h(logmean - np.log(a))
    chk = solve(k, W + H)
    mean = 2 * (P(hat) - P(chk) + n * chk * H)
    tld = solve(lambda al: -digamma(al), -logx.mean(1))
    scale = 2 * (P(hat) - P(tld) + n * tld * h(logmean - np.log(tld)))
    A = 2 * n * hat * H
    assert np.all(mean <= 2 * n * np.log1p(A / (2 * n)) + 1e-5 * (1 + A))
    assert np.all(mean >= n * np.log1p(A / n) - 1e-5 * (1 + A))
    return mean, scale, 2 * (P(hat) - P(np.full(reps, a))), hat, W


if __name__ == "__main__":
    al = np.logspace(-6, 3, 400)
    assert np.all((m(al) > 0.5) & (m(al) < 1 + 1e-9))
    b = np.logspace(-2, 4, 300)
    assert np.all(1 / np.expm1(2 * k(b)) <= b * (1 - m(b)) / m(b))  # reduction at n = 2
    lams = np.logspace(-5, 3.5, 90)
    for c in (0.1, 1.0, CRIT1, CRIT2, 12.0):
        t = np.array([tail(c, x) for x in lams])
        assert np.all(t <= np.exp(-c / 2)) and np.all(t >= chi2.sf(c, 1)) and np.all(np.diff(t) < 0)
    print("tail of D_lam between chi2_1 and chi2_2, decreasing in lam: ok")
    grid = np.logspace(-6, 4, 400)
    quant = []
    for x in grid:
        lo, hi = 3.8, 6.0
        for _ in range(50):
            mid = (lo + hi) / 2
            lo, hi = (mid, hi) if tail(mid, x) > 0.05 else (lo, mid)
        quant.append(lo)
    q = lambda lam: np.interp(np.log(lam), np.log(grid), quant)
    print("cutoff for lam = .1, .5, 1, 2, 5, 10, 50:", np.round(q(np.array([.1, .5, 1, 2, 5, 10, 50])), 2))

    reps = 40000
    print("sizes: mean@3.84 scale@3.84 | mean@5.99 scale@5.99 shape@3.84 | adaptive mean, scale")
    for n in (20, 100, 500):
        r = reps if n < 500 else 10000
        worst = np.zeros(7)
        print(f"n={n}: corner formula at 3.84, 5.99: {np.exp(-CRIT1*(n-1)/2/n):.4f} {np.exp(-CRIT2*(n-1)/2/n):.4f}")
        for lam in (1e-4, 0.01, 0.1, 0.5, 2, 10, n, 10 * n, 1000 * n):
            a = lam / n
            D, S, H, hat, W = statistics(n, a, r)
            err = a * (W - k(a))
            assert np.mean(err**2) < (1 / n + 1 / n**2) * 1.05
            ad = q(n * hat)
            out = [(D > CRIT1), (S > CRIT1), (D > CRIT2), (S > CRIT2), (H > CRIT1), (D > ad), (S > ad)]
            sizes = np.array([x.mean() for x in out])
            worst = np.maximum(worst, sizes)
            print(f"  n*shape={lam:<8g}", " ".join(f"{x:.4f}" for x in sizes))
        print("  worst           ", " ".join(f"{x:.4f}" for x in worst))
