"""Checks for gb2-knee.md: GB2 with all four coefficients free while the upper-tail shape k vanishes.

Part 1 tests the inequalities the proof uses, part 2 simulates the Poisson limit, part 3 compares the
limit with four-parameter fits by a separate optimizer on the same samples. About a minute on four cores.
--both checks the section on two small shapes: geometry, limit laws and full fits. --both 7 runs one cell. About six minutes on one core.
A knee is exp(-r), r(u) = q log(1 + exp(-(u-s)/w)). Coordinates: mean m = s + (psi(q)+gamma) w, widths w and v = w/q.
"""
import sys
import warnings
from concurrent.futures import ProcessPoolExecutor

import numpy as np
from scipy.optimize import minimize
from scipy.special import digamma, expit, gammaln, polygamma

G = np.euler_gamma
warnings.simplefilter("ignore")


# ---------------------------------------------------------------- part 1: the knee and its closure
def r_knee(u, m, w, v):
    """r at u, with the limits v = 0 (Gumbel), w = 0 (one-sided exponential), both (wall)."""
    if w < 1e-12 and v < 1e-12:
        return np.where(u > m, 0.0, np.inf)
    if w < 1e-12:
        return np.maximum(m + v - u, 0) / v
    if v < 1e-9 * w:
        return np.exp(np.minimum(-(u - m) / w - G, 700))
    q = w / v
    return q * np.logaddexp(0, -(u - m) / w - digamma(q) - G)


def inequalities(seed):
    rng = np.random.default_rng(seed)
    y = np.linspace(-60, 60, 24001)
    out = {"distance (1), smallest": np.inf, "rho derivative, largest": 0.0, "slope, largest": 0.0, "normalizer, largest": 0.0}
    for w0 in (0.1, 0.25, 0.5, 0.8, 1.0):  # q0 = w0/(1-w0), truth (0, w0, 1-w0)
        for delta in 10.0 ** np.arange(-2, 3.1, 0.5):
            u = np.sort(np.concatenate([y, y * max(delta, 1)]))
            base = np.exp(-r_knee(u, 0, w0, 1 - w0) / 2)
            for _ in range(60):
                d = rng.dirichlet(np.ones(3)) * rng.choice([-1, 1], 3) * delta
                if min(w0 + d[1], 1 - w0 + d[2]) < 0:
                    d[1:] = np.abs(d[1:])
                x = np.trapezoid((np.exp(-r_knee(u, d[0], w0 + d[1], 1 - w0 + d[2]) / 2) - base) ** 2, u)
                out["distance (1), smallest"] = min(out["distance (1), smallest"], x / min(delta, delta**2))
    for rho in np.concatenate([np.geomspace(1e-4, 0.5, 40), 1 - np.geomspace(1e-4, 0.5, 40)]):
        h = 1e-3 * min(rho, 1 - rho)
        r = r_knee(y, 0, rho, 1 - rho)
        dr = (r_knee(y, 0, rho + h, 1 - rho - h) - r_knee(y, 0, rho - h, 1 - rho + h)) / (2 * h)
        ok = (r < 1e12) & (r > 1e-9)
        weight = np.where(y < 0, (1 + np.abs(y)) * (1 + r**2), np.exp(-np.abs(y) / 2))
        out["rho derivative, largest"] = max(out["rho derivative, largest"], (np.abs(dr) / weight)[ok].max())
        out["slope, largest"] = max(out["slope, largest"], (np.abs(np.gradient(r, y)) / (1 + r))[ok].max())
        for k in np.geomspace(1e-3, 30, 30):
            q = rho / (1 - rho)
            big = gammaln(q + k) - gammaln(q) - gammaln(1 + k) - k * (digamma(q) + G)
            out["normalizer, largest"] = max(out["normalizer, largest"], abs(big) / (k * (1 + 1 / q)) ** 2)
    return out


# ---------------------------------------------------------------- part 2: the limit model
def peak(v):
    """Maximum over the first axis, with a parabola through the best grid point."""
    i, j = np.clip(v.argmax(0), 1, len(v) - 2), np.arange(v.shape[1])
    a, b, c = v[i - 1, j], v[i, j], v[i + 1, j]
    d = np.minimum(a - 2 * b + c, -1e-300)
    return np.maximum(v.max(0), np.where((b >= a) & (b >= c), b - (a - c) ** 2 / (8 * d), b))


def points(mu, q0, top, reps, rng):
    """Poisson points with intensity mu (1+e^-u)^-q0 below top, sorted, padded with 1e9."""
    nr, nl = rng.poisson(mu * top, reps), rng.poisson(mu / q0, reps)
    right = np.where(np.arange(nr.max() + 1) < nr[:, None], rng.random((reps, nr.max() + 1)) * top, np.inf)
    left = np.where(np.arange(nl.max() + 1) < nl[:, None], -rng.exponential(size=(reps, nl.max() + 1)) / q0, np.inf)
    u = np.concatenate([left, right], 1)
    keep = np.exp(-q0 * np.logaddexp(0, -np.abs(u)))  # thinning from the bound min(1, e^{q0 u})
    u = np.sort(np.where(rng.random(u.shape) < keep, u, np.inf), 1)
    return np.where(np.isfinite(u), u, 1e9)[:, : np.isfinite(u).sum(1).max() + 1]


def over_s(u, mu, w, q, s=None):
    """Maximum over s at given (w, q), one pair per row; concave in s."""
    need = mu * w / q  # sum of expit((s-u)/w) at the optimum
    lo = u[:, 0] - w * (np.log(np.maximum(40 * q / w / mu, 1)) + 4)
    last = np.where(u < 1e8, u, -np.inf).max(1) + 30 * w
    if s is None:
        j = np.ceil(2 * need).astype(int) - 1
        hi = np.where(j < u.shape[1], np.minimum(u[np.arange(len(u)), np.minimum(j, u.shape[1] - 1)], last), last)
        s, cold, steps = (lo + hi) / 2, 7, 14
    else:
        lo, hi, cold, steps = np.minimum(lo, s - 5 * w), np.maximum(last, s), 0, 5
    for z in range(steps):
        near = u[:, : int((u < (s + 22 * w)[:, None]).sum(1).max()) + 1]
        p = expit((s[:, None] - near) / w[:, None])
        total, slope = p.sum(1) + 1e-300, (p * (1 - p)).sum(1) / w + 1e-300
        up = total < need
        lo, hi = np.where(up, s, lo), np.where(up, hi, s)
        step = s + np.log(need / total) * total / slope
        s = np.where((z >= cold) & (step > lo) & (step < hi), step, (lo + hi) / 2)
    near = u[:, : int((u < (s + 32 * w)[:, None]).sum(1).max()) + 1]
    value = mu * (s + (digamma(q) + G) * w) - q * np.logaddexp(0, (s[:, None] - near) / w[:, None]).sum(1)
    return np.where(np.isfinite(value), value, -np.inf), np.where(np.isfinite(s), s, u[:, 0])


def inverse_trigamma(y):
    x = np.where(y > 1, 1 / np.sqrt(y) + 0.3 / np.maximum(y, 1), 1 / y + 0.5)
    for _ in range(7):
        x = x * np.exp(np.clip((polygamma(1, x) - y) / (-polygamma(2, x) * x), -1, 1))
    return x


def limit(u, mu, w0, q0, low, high):
    """2(sup L - sup over the null) for s = 0, w = w0, q = q0, all three, and the excess over the wall.
    w0 = 0 is the corner mu = 0, where the truth is a wall at 0."""
    rows = np.arange(len(u))
    one, first = np.ones(len(u)), u[:, 0]
    coarse, fine = np.exp(np.arange(np.log(low), np.log(high), 0.6)), np.exp(np.arange(np.log(low), np.log(high), 0.15))
    wall = mu * first
    # w = 0: for given kink s the slope has a closed form, and the best kink is at a point
    n = np.arange(u.shape[1])
    left = np.maximum(n * u - np.concatenate([np.zeros((len(u), 1)), np.cumsum(u, 1)[:, :-1]], 1), 0)
    laplace = np.where(u < 1e8, mu * u - 2 * np.sqrt(mu * left), -np.inf).max(1)

    def gumbel(w):  # v = 0
        return mu * (first + w * (G - 1 - np.log(np.exp(-(u - first[:, None]) / w).sum(1) / (mu * w))))

    best, lw, lv, s = -np.inf * one, 0 * one, 0 * one, first
    for w in coarse:
        for v in coarse:
            value, t = over_s(u, mu, w * one, w / v * one)
            up = value > best
            best, lw, lv, s = np.where(up, value, best), np.where(up, np.log(w), lw), np.where(up, np.log(v), lv), np.where(up, t, s)
    for h in 0.3 * 0.5 ** np.arange(7):
        for a, b in ((1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (-1, -1), (1, -1), (-1, 1)):
            value, t = over_s(u, mu, np.exp(lw + h * a), np.exp(lw + h * a - lv - h * b), s)
            up = value > best
            best, lw, lv, s = np.where(up, value, best), np.where(up, lw + h * a, lw), np.where(up, lv + h * b, lv), np.where(up, t, s)

    def scale_held(w):
        total = np.logaddexp(0, -u / w).sum(1)
        q = inverse_trigamma(np.maximum(total / (mu * w), 1e-12))
        return mu * w * (digamma(q) + G) - q * total

    gumbels = peak(np.array([gumbel(w) for w in fine]))
    null_s = peak(np.array([scale_held(w) for w in fine]))
    null_s = np.maximum.reduce([null_s, np.where(first > 0, wall, -np.inf), -2 * np.sqrt(mu * np.maximum(-u, 0).sum(1))])
    null_q = np.maximum(peak(np.array([over_s(u, mu, w * one, q0 * one)[0] for w in fine * min(1.0, q0)])), wall)
    if w0 > 0:
        null_w = np.maximum(peak(np.array([over_s(u, mu, w0 * one, w0 / v * one)[0] for v in fine])), gumbel(w0))
        truth = mu * w0 * (digamma(q0) + G) - q0 * np.logaddexp(0, -u / w0).sum(1)
    else:
        null_w, truth = laplace, 0 * one
    full = np.maximum.reduce([best, wall, laplace, gumbels, null_s, null_w, null_q])
    return [2 * (full - x) for x in (null_s, null_w, null_q, truth, wall)]


def window(mu, q0):
    """Range of widths to search, in units of the true w."""
    spread = 1 + 1 / q0
    return 0.1, 8 / mu if mu * spread <= 1 else spread * (1 + 8 / np.sqrt(mu * spread))


def limit_job(job):
    mu, q0, reps, seed = job
    rng = np.random.default_rng(seed)
    if mu == 0:
        return limit(rng.exponential(size=(reps, 90)).cumsum(1), 1.0, 0.0, q0, 0.05, 8.0)
    low, high = window(mu, q0)
    return limit(points(mu, q0, 8 * high + 3, reps, rng), mu, 1.0, q0, low, high)


# ---------------------------------------------------------------- part 3: GB2 fits at finite n
def finite_job(job):
    """Four-parameter GB2 fits to samples of size n, and the limit statistics of the same points."""
    n, mu, q0, reps, seed = job
    rng = np.random.default_rng(seed)
    k0 = mu / n
    z = np.log(rng.gamma(q0, size=(reps, n))) - np.log(rng.gamma(k0 + 1, size=(reps, n))) - np.log(rng.random((reps, n))) / k0
    z = np.sort(z, 1)
    low, high = window(mu, q0)
    # the time change flattens the exponential tail; beyond n/mu the limit process gets fresh points
    u = np.where(z > 0, -np.expm1(-k0 * np.maximum(z, 0)) / k0, z)
    far = n / mu + rng.exponential(size=(reps, int(mu * max(8 * high - n / mu, 0)) + 40)).cumsum(1) / mu
    lim = np.array(limit(np.concatenate([u, far], 1), mu, 1.0, q0, low, high))[:4]
    out = []
    for x in z:
        mean, first = x.mean(), x[0]

        def fit(s, w, q):  # log-likelihood of log X, maximized over k
            y = (x - s) / w
            a = np.logaddexp(0, -y).sum()
            b, k = a + y.sum(), max(1e-9, w / max(mean - s, 1e-9))
            for _ in range(8):
                g = n * (digamma(q + k) - digamma(k)) - b
                h = n * (polygamma(1, q + k) - polygamma(1, k))
                k *= np.exp(np.clip(-g / (h * k + g), -2, 2)) if h * k + g < 0 else 1.5
            value = n * (gammaln(q + k) - gammaln(q) - gammaln(k) - np.log(w)) - k * b - q * a
            return value if np.isfinite(value) else -1e12

        bound = lambda t: np.exp(np.clip(t, -6, 7))
        wall = -n * np.log(mean - first) - n
        mid = lambda t: (t[0] - (digamma(bound(t[1]) / bound(t[2])) + G) * bound(t[1]), bound(t[1]), bound(t[1]) / bound(t[2]))
        goals = (lambda t: -fit(*mid(t)), lambda t: -fit(0.0, bound(t[1]), bound(t[1]) / bound(t[2])),
                 lambda t: -fit(t[0], 1.0, bound(t[2])), lambda t: -fit(t[0], bound(t[1]), q0))
        best = [wall, wall if first > 0 else -1e12, -1e12, wall, fit(0.0, 1.0, q0)]
        for start in range(5):
            t0 = np.array([0, 0, 0.0]) if start == 0 else np.array([rng.choice(x[:5]), *rng.normal(0, 1.3, 2)])
            for i, goal in enumerate(goals):
                best[i] = max(best[i], -minimize(goal, t0, method="Nelder-Mead", options={"xatol": 1e-4, "fatol": 1e-4, "maxiter": 400}).fun)
        out.append([2 * (max(best) - b) for b in best[1:]])
    return np.array(out).T, lim


# ---------------------------------------------------------------- both shapes small (--both)
def log_density(z, s, a, b, w):
    """log f split into an asymmetric Laplace law with rates a (right), b (left) and the rounding of its kink."""
    x, k, q = z - s, a * w, b * w
    kink = (a + b) * w * np.log1p(np.exp(-np.abs(x) / w)) if w > 0 else 0
    return (np.log(a * b / (a + b)) + gammaln(1 + k + q) - gammaln(1 + k) - gammaln(1 + q)
            - a * np.maximum(x, 0) - b * np.maximum(-x, 0) - kink)


def geometry(seed):
    """Riccati equation of the regular chart, and squared Hellinger distance over its value in Lemma 4."""
    rng = np.random.default_rng(seed)
    y, e, worst, ratio = np.linspace(-3, 3, 13), 1e-4, 0.0, []
    for k, q in np.exp(rng.normal(0, 1.5, (50, 2))):
        h = np.sqrt((k + q) / (k * q))
        f = [-log_density(np.log(q / k) + h * (y + d), 0, k, q, 1) for d in (-e, 0, e)]
        slope, curve = (f[2] - f[0]) / (2 * e), (f[2] - 2 * f[1] + f[0]) / e**2
        worst = max(worst, np.abs(curve - 1 - (k - q) / np.sqrt(k * q * (k + q)) * slope + slope**2 / (k + q)).max())
    for _ in range(3000):
        a0, w0 = 10 ** rng.uniform(-3, 0), 10 ** rng.uniform(-4, -1)
        d = rng.normal(size=4)
        d *= 10 ** rng.uniform(-3, -0.7) / np.linalg.norm(d)
        alpha, s, v, x = d[0] * np.sqrt(a0), d[1], 1 + d[2], abs(w0**1.5 + d[3])
        t = np.geomspace(1e-7, 60 / a0, 3000)
        z = np.sort(np.concatenate([-t, t, s - t, s + t]))
        root = [np.exp(log_density(z, *p) / 2) for p in ((0, a0, 1, w0), (s, a0 * np.exp(alpha), 1 / v, x ** (2 / 3)))]
        ratio.append(np.trapezoid((root[0] - root[1]) ** 2, z) / (alpha**2 + a0 * (s**2 + (v - 1) ** 2 + (x - w0**1.5) ** 2)))
    return worst, min(ratio), max(ratio)


def kink_curve(tau, reps, rng, m=250):
    """2 sup of the curved Gaussian experiment for the width of the kink, truth t0^3 = tau."""
    x = np.linspace(max(0, np.sqrt(tau) - 9), np.sqrt(tau) + 10.3, m)
    t = np.unique(np.append(x, np.sqrt(tau))) ** (2 / 3)
    u = np.geomspace(1e-5, 40, 4000) * t[-1]
    phi = t[:, None] * np.log1p(np.exp(-u / np.maximum(t, 1e-12)[:, None]))
    phi -= phi[np.argmin(np.abs(t - tau ** (1 / 3)))]
    cov = 2 * (phi * np.gradient(u)) @ phi.T
    l, vec = np.linalg.eigh(cov)
    return 2 * ((vec * np.sqrt(np.maximum(l, 0))) @ rng.normal(size=(len(t), reps)) - np.diag(cov)[:, None] / 2).max(0)


def exponential_edge(mu, reps, rng):
    """Scale, power and all three knee coefficients when the true knee is a one-sided exponential with slope 1."""
    high = 2 + 8 / np.sqrt(mu) + (4 / mu if mu < 1 else 0)
    top = 8 * high + 3
    nl, nr = rng.poisson(mu, reps), rng.poisson(mu * top, reps)
    left = np.where(np.arange(nl.max() + 1) < nl[:, None], -rng.exponential(size=(reps, nl.max() + 1)), np.inf)
    right = np.where(np.arange(nr.max() + 1) < nr[:, None], rng.random((reps, nr.max() + 1)) * top, np.inf)
    u = np.sort(np.concatenate([left, right], 1), 1)
    u = np.where(np.isfinite(u), u, 1e9)
    d = limit(u, mu, 0.0, 1.0, 0.04, high)
    return d[0], d[1], d[3] + 2 * mu + 2 * np.maximum(-u, 0).sum(1)


def small_shape_fits(n, k0, q0, reps, rng):
    """Four-parameter fits in units where the left rate is 1: statistics for the scale, the power and all four."""
    a0 = k0 / q0
    p0 = np.array([0, np.log(a0), 0, np.log(q0)])
    unit = np.array([np.sqrt((1 + a0) / (n * a0)), 1 / np.sqrt(n * a0), 1 / np.sqrt(n * a0), 0.5])

    def negative(t, z):
        a, b, w = np.exp(t[1:])
        x, k, q = z - t[0], a * w, b * w
        e, left = expit(-x / w), np.logaddexp(0, -x / w).sum()
        dk, dq = n * (digamma(k + q) - digamma(k)) - left, n * (digamma(k + q) - digamma(q)) - left
        f = n * (gammaln(k + q) - gammaln(k) - gammaln(q) - t[3]) - a * x.sum() - (k + q) * left
        return -f, -np.array([a * n - (a + b) * e.sum(), k * dk - a * x.sum(), q * dq, k * dk + q * dq - n - (a + b) * (x * e).sum()])

    def fit(z, free, log_w):
        base = np.append(p0[:3], log_w)

        def goal(y):
            t = base.copy()
            t[free] += y * unit[free]
            f, g = negative(t, z)
            return (f, g[free] * unit[free]) if np.isfinite(f) and np.isfinite(g).all() else (1e10, 0 * y)

        options = {"maxiter": 60, "maxfun": 120}
        return -minimize(goal, np.zeros(len(free)), jac=True, method="L-BFGS-B", bounds=[(-12, 12)] * len(free), options=options).fun

    draw = lambda k: np.log(rng.gamma(k + 1, size=n)) + np.log(rng.random(n)) / k
    out = []
    for _ in range(reps):
        z = q0 * (draw(q0) - draw(k0))
        scale = max(fit(z, [1, 2, 3], p0[3] + c) for c in (-1, 0, 0.5))
        power = fit(z, [0, 1, 2], p0[3])
        full = max([scale, power] + [fit(z, [0, 1, 2, 3], p0[3] + np.log(c)) for c in (0.1, 0.4, 1, 2)])
        out.append([2 * (full - scale), 2 * (full - power), 2 * (full + negative(p0, z)[0])])
    return np.array(out).T


def both(part=None):
    """All cells, or only cell number `part`. Each cell has its own seed and takes under a minute."""
    def show(name, x):
        spread = np.std([np.quantile(rng.choice(x, len(x)), 0.95) for _ in range(100)])
        return f" | {name} {100 * np.mean(x > 3.841):5.2f} {np.quantile(x, 0.95):6.3f} ({spread:.3f})"

    cells = [("curve", x) for x in (0, 1, 2, 4, 6, 8, 11, 16, 40)] + [("edge", x) for x in (0.3, 1.0, 2.0, 3.0, 4.0, 6.0, 8.0, 12.0)]
    cells += [("fits", x) for x in ((250, 0.2, 0.2), (2000, 0.1, 0.1), (2000, 0.04, 0.04), (2000, 0.03, 0.15))]
    if part in (None, 0):
        print("Riccati error %.1e, squared distance over Lemma 4 from %.3f to %.3f" % geometry(1))
        print("size of 3.84 in percent, 95% quantile (s.e.)", flush=True)
    for i, (kind, x) in enumerate(cells):
        if part not in (None, i):
            continue
        rng = np.random.default_rng(i)
        if kind == "curve":
            d = np.concatenate([kink_curve(x, 40000, rng) for _ in range(5)])
            print(f"tau {x}" + show("width", d) + show("all four", d + rng.chisquare(3, d.size)), flush=True)
        elif kind == "edge":
            d = exponential_edge(x, 3000, rng)
            print(f"mu {x}" + "".join(map(show, ("scale", "power", "three", "all four"), (*d, d[2] + rng.chisquare(1, 3000)))), flush=True)
        else:
            n, k0, q0 = x
            d = small_shape_fits(n, k0, q0, 2000, rng)
            print(f"fits n {n} k0 {k0} q0 {q0} tau {n * k0 * q0 * (k0 + q0):.2f}" + "".join(map(show, ("scale", "power", "all four"), d)), flush=True)


if __name__ == "__main__" and "--both" in sys.argv:
    both(int(sys.argv[2]) if len(sys.argv) > 2 else None)
elif __name__ == "__main__":
    print("constants in the inequalities:", {k: round(float(v), 4) for k, v in inequalities(1).items()})
    print("limit: size of 3.84 and 5.99 in percent, 95% quantile, for scale | power | shape q | all three")
    cells = [(0.0, 1.0), (1.0, 0.3), (3.0, 0.3), (2.0, 1.0), (4.0, 1.0), (12.0, 1.0), (4.0, 5.0), (8.0, 50.0), (0.4, 0.1)]
    with ProcessPoolExecutor(4) as pool:
        fits = [pool.submit(finite_job, j) for j in ((100, 4.0, 1.0, 40, 1), (1000, 4.0, 1.0, 40, 2))]
        jobs = [(mu, q0, 1000, 10 * i + s) for i, (mu, q0) in enumerate(cells) for s in range(2)]
        runs = list(pool.map(limit_job, jobs))
        for i, (mu, q0) in enumerate(cells):
            d = [np.concatenate(x) for x in zip(*runs[2 * i : 2 * i + 2])]
            row = " | ".join(f"{100*np.mean(x > 3.841):5.1f} {100*np.mean(x > 5.991):5.1f} {np.quantile(x, .95):5.2f}" for x in d[:4])
            print(f"mu {mu:4.1f} q0 {q0:4.1f} | {row}" + (f" | P(sup above wall) {np.mean(d[4] > .02):.3f}" if mu == 0 else ""))
        for f, n in zip(fits, (100, 1000)):
            full, lim = f.result()
            gap = np.abs(full - lim)
            print(f"n = {n}: |D(GB2 fit) - D(limit)| on the same samples, median", np.median(gap, 1).round(3), "90%", np.quantile(gap, .9, 1).round(3),
                  "max of D(limit) - D(fit)", (lim - full).max(1).round(2))
