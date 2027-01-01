"""Checks for lost-knee.md: scale and knee width both unknown while the index vanishes.

Part 1 simulates the Poisson limit for three knee shapes, part 2 fits the full
three-parameter generalized gamma at finite n. They share only the peak interpolation.
About two minutes on four cores; with --all every cell of the table, about six.
"""
import sys
from concurrent.futures import ProcessPoolExecutor

import numpy as np
from scipy.special import digamma, expit, gammaln, log_ndtr

EULER = np.euler_gamma
# r(y), its slope, constant k0 in the normalizer (log c_a = log a + a k0/c), left end of the simulation
KNEES = {
    "generalized gamma": (lambda y: np.exp(-y), lambda y: -np.exp(-y), EULER, -4.0),
    "Burr": (lambda y: np.logaddexp(0, -y), lambda y: -expit(-y), 0.0, -14.0),
    "ex-Gaussian": (lambda y: -log_ndtr(y), lambda y: -np.exp(-y * y / 2 - log_ndtr(y)) / np.sqrt(2 * np.pi), 0.0, -6.0),
}


def peak(v):
    """Maximum over the first axis, with a parabola through the best grid point."""
    i, j = np.clip(v.argmax(0), 1, len(v) - 2), np.arange(v.shape[1])
    a, b, c = v[i - 1, j], v[i, j], v[i + 1, j]
    d = np.minimum(a - 2 * b + c, -1e-300)
    return np.maximum(v.max(0), np.where((b >= a) & (b >= c), b - (a - c) ** 2 / (8 * d), b))


def limit(job):
    """Poisson points with intensity mu exp(-r(u)); l(s,c) = mu(s + k0/c) - sum r(c(u - s))."""
    name, mu, reps, seed = job
    r, dr, k0, left = KNEES[name]
    rng = np.random.default_rng(seed)
    lo = 0.03 * min(1.0, mu) if mu <= 2 else 0.25  # wide knees matter when mu is small
    top = 6.0 / lo
    grid = np.exp(np.arange(np.log(lo), np.log(60.0), 0.15))
    size = int(mu * (top - left) + 7 * np.sqrt(mu * (top - left)) + 5)
    u = left + np.cumsum(rng.exponential(size=(reps, size)), 1) / mu
    u = np.where((u < top) & (rng.random(u.shape) < np.exp(-r(np.minimum(u, top)))), u, np.inf)
    u.sort(1)
    u = u[:, : max(1, int(np.isfinite(u).sum(1).max()))]
    first = u[:, 0]
    far = np.where(np.isfinite(u), u, 1e6)
    full, null = [], []
    with np.errstate(over="ignore"):
        for c in np.append(grid, 1.0):
            a, b = first - 60 / c, first + 60 / c  # slope in s is decreasing
            for _ in range(26):
                s = (a + b) / 2
                up = mu + c * dr(c * (far - s[:, None])).sum(1) > 0
                a, b = np.where(up, s, a), np.where(up, b, s)
            full.append(mu * (s + k0 / c) - r(c * (far - s[:, None])).sum(1))
            null.append(mu * k0 / c - r(c * far).sum(1))
    full, null = np.array(full), np.array(null)
    wall = mu * first  # c = infinity
    best = np.maximum(peak(full[:-1]), wall)
    zero = np.maximum(peak(null[:-1]), np.where(first > 0, 0.0, -np.inf))
    low = np.mean(full[:-1].argmax(0) == 0)
    return (name, mu), 2 * (best - zero), 2 * (best - full[-1]), 2 * (best - null[-1]), low


def separation(name):
    """Smallest d^2 / min(delta, delta^2), d^2 = int (exp(-r((u-s)/w)/2) - exp(-r(u)/2))^2 du,
    delta = |s| + |w - 1|: the geometric inequality (1) of lost-knee.md."""
    r = KNEES[name][0]
    ratios = []
    for delta in 10.0 ** np.arange(-2, 4.01, 0.5):
        u = np.sort(np.concatenate([np.linspace(-40, 40, 4001), np.linspace(-40, 40, 4001) * max(delta, 1)]))
        base = np.exp(-r(np.maximum(u, -700)) / 2)
        for v in np.linspace(-1, 1, 41):
            for side in (-1, 1):
                w = 1 + side * delta * (1 - abs(v))
                if w < 0:
                    continue
                y = np.clip((u - delta * v) / max(w, 1e-9), -700, 1e300)
                gap = (np.exp(-r(y) / 2) - base) ** 2
                ratios.append(np.trapezoid(gap, u) / min(delta, delta**2))
    return min(ratios), max(ratios)


def shape(f, w):
    """Solve f(k) = w for decreasing f, by bisection in log k."""
    lo, hi = np.full(w.shape, -25.0), np.full(w.shape, 16.0)
    for _ in range(48):
        m = (lo + hi) / 2
        up = f(np.exp(m)) > w
        lo, hi = np.where(up, m, lo), np.where(up, hi, m)
    return np.exp((lo + hi) / 2)


def finite(job):
    """Generalized gamma with shape mu/n, power 1, scale 1; a gamma fit for each power."""
    n, mu, reps, seed = job
    rng = np.random.default_rng(seed)
    k0 = mu / n
    x = np.log(rng.gamma(k0 + 1, size=(reps, n))) + np.log(rng.random((reps, n))) / k0
    grid = np.exp(np.arange(np.log(0.02 * mu), np.log(3e3 * mu + 30), 0.12))
    top, total = x.max(1), x.sum(1)
    full, null = [], []
    with np.errstate(over="ignore"):
        for c in np.append(grid, 1.0):
            part = np.exp(c * (x - top[:, None])).sum(1)
            mean = c * top + np.log(part / n)
            k = shape(lambda k: np.log(k) - digamma(k), mean - c * total / n)
            full.append(n * np.log(c) + (c * k - 1) * total - n * (gammaln(k) - k * (np.log(k) - mean) + k))
            k = shape(lambda k: -digamma(k), -c * total / n)
            null.append(n * np.log(c) + (c * k - 1) * total - n * gammaln(k) - np.exp(c * top) * part)
    full, null = np.array(full), np.maximum(np.array(null), -1e12)
    best = peak(full[:-1])
    return (f"n = {n}", mu), 2 * (best - peak(null[:-1])), 2 * (best - full[-1]), 2 * (best - null[-1]), 0.0


def finite_closed(job):
    """Burr or ex-Gaussian at finite n; given (s, w) the index has a closed form."""
    name, n, mu, reps, seed = job
    rng = np.random.default_rng(seed)
    a0 = mu / n
    r = KNEES[name][0]
    if name == "Burr":
        z = -np.log(rng.random((reps, n))) / a0
        z = z + np.log(-np.expm1(-z))
    else:
        z = rng.standard_normal((reps, n)) + rng.exponential(size=(reps, n)) / a0 - a0
    first, mean = z.min(1), z.mean(1)

    def fit(s, w):
        knee = r((z - s[:, None]) / w).sum(1)
        m = mean - s
        if name == "Burr":  # a e^{-a(z-s)} e^{-(1+aw) r}
            return np.where(m + w * knee / n > 0, -n * np.log(np.abs(m + w * knee / n)) - n - knee, -1e12)
        a = 2 / (m + np.sqrt(m * m + 4 * w * w))  # a e^{-(aw)^2/2 - a(z-s)} Phi((z-s)/w)
        return n * np.log(a) - n * (a * w) ** 2 / 2 - a * n * m - knee

    def over_s(w):
        grid = [first + w * t for t in np.linspace(-12, 5, 18)]
        vals = np.array([fit(s, w) for s in grid])
        mid = np.array(grid)[vals.argmax(0), np.arange(reps)]
        a, b = mid - w, mid + w
        for _ in range(16):
            c, d = b - 0.618 * (b - a), a + 0.618 * (b - a)
            up = fit(c, w) < fit(d, w)
            a, b = np.where(up, c, a), np.where(up, b, d)
        return np.maximum(vals.max(0), fit((a + b) / 2, w))

    widths = np.exp(np.arange(np.log(0.01), np.log(16 / min(mu, 1)), 0.2))
    zero = np.zeros(reps)
    full = peak(np.array([over_s(w) for w in widths]))
    full = np.maximum(full, -n * np.log(mean - first) - n)
    null = peak(np.array([fit(zero, w) for w in widths]))
    null = np.maximum(null, np.where(first > 0, -n * np.log(np.maximum(mean, 1e-9)) - n, -1e12))
    one = over_s(1.0)
    return (f"{name}, {n}", mu), 2 * (full - null), 2 * (full - one), 2 * (full - fit(zero, 1.0)), 0.0


def show(pool, f, jobs):
    cells = {}
    for key, *values in pool.map(f, jobs):
        cells.setdefault(key, []).append(values)
    for (name, mu), runs in cells.items():
        out = f"{name:18s} {mu:5.1f}"
        for i in (0, 1, 2):
            d = np.concatenate([v[i] for v in runs])
            out += f" | {100*np.mean(d > 3.841):5.1f} {100*np.mean(d > 5.991):5.1f} {np.quantile(d, .95):5.2f}"
        print(out + f" | {100*np.mean([v[3] for v in runs]):.1f}", flush=True)


ALL = (0.1, 1.0, 2.0, 4.0, 6.0, 8.0, 12.0, 24.0, 48.0)

if __name__ == "__main__":
    cells = ALL if "--all" in sys.argv else (0.1, 1.0, 4.0, 8.0)
    for name in KNEES:
        print("d^2 / min(delta, delta^2), smallest and largest:", name, "%.3f %.3f" % separation(name))
    print("rejection at 3.84 and 5.99 in percent, 95% quantile: scale | width | both; last: % of fits at the lower grid end")
    with ProcessPoolExecutor(4) as pool:
        jobs = [(k, m, 1500 if m < 20 else 400, 100 * i + 10 * j + s) for i, k in enumerate(KNEES)
                for j, m in enumerate(ALL) if m in cells for s in range(4)]
        show(pool, limit, jobs)
        jobs = [(n, m, 4000, 1000 + 10 * i + s) for i, (n, m) in
                enumerate(((50, 1.0), (50, 4.0), (300, 0.1), (300, 1.0), (300, 4.0), (300, 8.0))) for s in range(2)]
        show(pool, finite, jobs)
        if "--all" in sys.argv:
            jobs = [(k, 300, m, 750, 5000 + 100 * i + 10 * j + s) for i, k in enumerate(("Burr", "ex-Gaussian"))
                    for j, m in enumerate((2.0, 4.0)) for s in range(4)]
            show(pool, finite_closed, jobs)
