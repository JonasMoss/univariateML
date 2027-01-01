"""Check Theorem 9 (vanishing-index.md) on a family not treated by hand:
Z = s + N(0,1) + Exp(a), both s and a unknown (the ex-Gaussian with known sd).

log f = log a + a^2/2 - a*y + log Phi(y - a), y = z - s.
Prints rejection rates in percent and the largest gaps |D_s - K| and
|D_s - D_m|, where K has the index known and D_m tests m = s + log a.
Runs in about a minute.
"""
import numpy as np
from scipy.special import log_ndtr

RNG = np.random.default_rng(20270101)


def ll(z, s, a):
    """Log-likelihood; z is (reps, n), s and a are (reps,)."""
    y = z - s[:, None] - a[:, None]
    n = z.shape[1]
    return n * (np.log(a) - a * a / 2) - a * y.sum(1) + log_ndtr(y).sum(1)


def golden(f, lo, hi, it):
    """Vectorized golden-section maximum of f on [lo, hi]."""
    g = (np.sqrt(5) - 1) / 2
    c, d = hi - g * (hi - lo), lo + g * (hi - lo)
    fc, fd = f(c), f(d)
    for _ in range(it):
        left = fc > fd
        hi, lo = np.where(left, d, hi), np.where(left, lo, c)
        c2, d2 = hi - g * (hi - lo), lo + g * (hi - lo)
        new = np.where(left, c2, d2)
        fn = f(new)
        fc, fd = np.where(left, fn, fd), np.where(left, fc, fn)
        c, d = c2, d2
    return (lo + hi) / 2, np.maximum(fc, fd)


def over_s(z, a):
    """Maximum over s for fixed a; concave in s."""
    return golden(lambda s: ll(z, s, a), z.min(1) - 8, z.mean(1) + 1, 38)[1]


def over_a(h, a0, reps):
    """Global grid in log a, then a local search around the best point."""
    grid = np.linspace(-1.6, 1.6, 15)
    val = np.array([h(np.full(reps, a0 * np.exp(t))) for t in grid])
    t, w = grid[val.argmax(0)], grid[1] - grid[0]
    return golden(lambda u: h(a0 * np.exp(u)), t - w, t + w, 16)[1]


def cell(n, lam, reps):
    a0 = lam / n
    z = RNG.standard_normal((reps, n)) + RNG.exponential(size=(reps, n)) / a0
    at0, zero = np.full(reps, a0), np.zeros(reps)
    full = over_a(lambda a: over_s(z, a), a0, reps)
    null_s = over_a(lambda a: ll(z, zero, a), a0, reps)
    null_m = over_a(lambda a: ll(z, np.log(a0 / a), a), a0, reps)
    known = over_s(z, at0)
    ds, dm, da = (2 * (full - v) for v in (null_s, null_m, known))
    k = 2 * (known - ll(z, zero, at0))
    return ds, dm, da, k


if __name__ == "__main__":
    print("   n  lambda |  s:3.84 s:5.99 | m:5.99 | a:3.84 | K:5.99 | "
          "median, 95% of |Ds-K| | of |Dm-Ds|")
    for n, reps in ((20, 2000), (200, 1000)):
        for lam in (1e-3, 0.5, 2.0, 10.0):
            ds, dm, da, k = cell(n, lam, reps)
            r = lambda d, c: 100 * np.mean(d > c)
            q = lambda d: np.quantile(np.abs(d), [0.5, 0.95])
            print(f"{n:4d} {lam:7.3f} | {r(ds,3.841):6.1f} {r(ds,5.991):6.1f} |"
                  f" {r(dm,5.991):6.1f} | {r(da,3.841):6.1f} | {r(k,5.991):6.1f}"
                  f" | {q(ds-k)[0]:.3f} {q(ds-k)[1]:.3f} |"
                  f" {q(dm-ds)[0]:.3f} {q(dm-ds)[1]:.3f}", flush=True)
        c = np.array([3.841, 5.991])
        print("  corner formula", 100 * np.exp(-c * (n - 1) / (2 * n)))
