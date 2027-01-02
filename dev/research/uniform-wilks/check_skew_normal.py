"""Checks for skew-normal.md: three-parameter skew normal over its closed parameter space.

Part 1 tests the two analytic inputs of the proofs, part 2 simulates the limit laws, part 3 maximizes
the full likelihood over the closure at finite n. Under a minute on four idle cores.
--long prints the larger table of limit quantiles instead.
"""
import sys
from concurrent.futures import ProcessPoolExecutor

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import log_ndtr
from scipy.stats import chi2

B, K3 = np.sqrt(2 / np.pi), (4 - np.pi) / 2


def mills(z, l):
    return np.exp(-z * z / 2 - l) / np.sqrt(2 * np.pi)


def peak(v):
    """Maximum over the first axis, with a parabola through the best grid point."""
    i, j = np.clip(v.argmax(0), 1, len(v) - 2), np.arange(v.shape[1])
    a, b, c = v[i - 1, j], v[i, j], v[i + 1, j]
    d = np.minimum(a - 2 * b + c, -1e-300)
    with np.errstate(all="ignore"):
        top = np.where((b >= a) & (b >= c) & np.isfinite(a + c), b - (a - c) ** 2 / (8 * d), b)
    return np.maximum(v.max(0), top)


def newton(fun, p, lo, hi, tol=1e-7):
    """Maximize a concave function of one variable per row by safeguarded Newton; fun gives value, slope, curvature."""
    a, b = np.full(p.shape, lo), np.full(p.shape, hi)
    for k in range(60):
        v, g, h = fun(p)
        step = g / np.maximum(h, 1e-300)
        todo = np.abs(g * step) > tol
        if not todo.any():
            break
        a, b = np.where(g > 0, p, a), np.where(g <= 0, p, b)
        jump = 3 * (1 + np.abs(p))
        new = p + np.clip(step, -jump, jump)
        with np.errstate(invalid="ignore"):
            mid = np.where(np.isfinite(a) & np.isfinite(b), (a + b) / 2, p + np.sign(g) * jump)
        p = np.where(todo, np.where((new <= a) | (new >= b) | (k > 30), mid, new), p)
    return v, p


def knee(x, w, lo=-np.inf):
    """sup over c in [lo, inf] of sum w log Phi(c x), by rows. Infinite c is the half-normal wall."""
    use = w > 0
    out = -np.log(2) * (w * (x == 0)).sum(1)
    two = ~(np.where(use, x >= 0, True).all(1) | np.where(use, x <= 0, True).all(1))
    if two.any():
        y, v = np.broadcast_to(x, w.shape)[two], w[two]
        y = np.where(v > 0, y, 0)
        y = y / np.sqrt((v * y * y).sum(1) / v.sum(1))[:, None]

        def f(c):
            z = c[:, None] * y
            l = log_ndtr(z)
            q = mills(z, l)
            return (v * l).sum(1), (v * y * q).sum(1), (v * y * y * q * (z + q)).sum(1)

        out[two] = newton(f, np.full(len(y), 0.5 if lo == 0 else 0.0), lo, np.inf, 1e-6)[0]
    return out


def limit(job):
    """Poisson limit at the half-normal edge, mu = n sqrt(2/pi) / alpha. Statistics for xi and alpha."""
    mu, reps, seed = job
    rng = np.random.default_rng(seed)
    m, left = (mu, -6.0) if mu else (1.0, 0.0)
    top = max(20.0, 80 / m) if m < 5 else 18.0
    size = int(m * (top - left) + 7 * np.sqrt(m * (top - left)) + 5)
    u = left + np.cumsum(rng.exponential(size=(reps, size)), 1) / m
    w = (u < top) & ((np.log(rng.random(u.shape)) < log_ndtr(u)) if mu else True)
    first = np.where(w, u, np.inf).min(1)
    w = w.astype(float)
    at = lambda s: m * s + knee(u - s[:, None], w, 0.0)
    gaps = np.exp(np.linspace(np.log(0.03), np.log(10), 30)) / (m if m < 1 else m**0.5)
    full = np.maximum(peak(np.array([at(first + g) for g in gaps])), m * first)
    if m >= 3:
        full = np.maximum(full, peak(np.array([at(np.full(reps, t)) for t in np.linspace(-6, 8, 36) / m**0.5])))

    def width_one(s):
        z = u - s[:, None]
        l = log_ndtr(z)
        q = mills(z, l)
        return m * s + (w * l).sum(1), m - (w * q).sum(1), (w * q * (z + q)).sum(1)

    alpha = newton(width_one, np.minimum(first, 0), -np.inf, np.inf)[0] if mu else m * first
    return ("limit", mu), np.array([2 * (full - at(np.zeros(reps))), 2 * (full - alpha)])


def scan(x, w, n):
    """Suprema over the closure with omega free and with omega = 1 (log 2 and 2 pi dropped). Given xi the fit has
    omega^2 = mean (x-xi)^2 and a concave problem in alpha/omega; xi outside the sample range never wins."""
    lo, hi = np.where(w > 0, x, np.inf).min(1), np.where(w > 0, x, -np.inf).max(1)
    m = (w * x).sum(1) / n
    v = (w * x * x).sum(1) / n - m * m
    gauss = (lambda t: -n / 2 * np.log(v + (m - t) ** 2) - n / 2, lambda t: -n / 2 * (v + (m - t) ** 2))
    g = np.exp(np.linspace(np.log(0.02 / n), np.log(0.03), 20))[:-1]
    g = np.concatenate([g, np.linspace(0.03, 0.97, 44), 1 - g[::-1]])
    t = lo + g[:, None] * (hi - lo)
    k = np.array([knee(x - s[:, None], w) for s in t])
    out = []
    for f in gauss:
        val = f(t) + k
        i, j = np.clip(val.argmax(0), 1, len(g) - 2), np.arange(len(lo))
        fine = [t[i - 1, j] + r * (t[i + 1, j] - t[i - 1, j]) for r in np.linspace(0, 1, 9)]
        val = np.maximum(val.max(0), peak(np.array([f(s) + knee(x - s[:, None], w) for s in fine])))
        out.append(np.maximum(val, np.maximum(f(lo), f(hi))))
    return out


def slant_held(x, n, a):
    """Shape held: jointly concave in eta = 1/omega and u = xi/omega. Damped Newton."""
    if np.isinf(a):
        return -n / 2 * np.log(((x - x.min(1, keepdims=True)) ** 2).mean(1)) - n / 2
    d = a / np.hypot(1, a)
    e = np.sqrt(1 - B * B * d * d) / x.std(1)
    u = x.mean(1) * e - B * d

    def val(e, u):
        z = e[:, None] * x - u[:, None]
        l = log_ndtr(a * z)
        with np.errstate(invalid="ignore", divide="ignore"):
            return np.where(e > 0, n * np.log(np.abs(e)) - (z * z).sum(1) / 2 + l.sum(1), -np.inf), z, l

    f, z, l = val(e, u)
    for _ in range(60):
        q = mills(a * z, l)
        s, c = a * q - z, 1 + a * a * q * (a * z + q)
        ge, gu = n / e + (s * x).sum(1), -s.sum(1)
        aa, cc, m = n / e**2 + (c * x * x).sum(1), c.sum(1), -(c * x).sum(1)
        det = aa * cc - m * m
        de, du = (cc * ge - m * gu) / det, (aa * gu - m * ge) / det
        gain = ge * de + gu * du
        if gain.max() < 1e-7:
            break
        t = np.ones(len(x))
        for _ in range(40):
            fn, zn, ln = val(e + t * de, u + t * du)
            bad = ~(fn >= f + 0.1 * t * gain - 1e-9 * np.abs(f))
            if not bad.any():
                break
            t = np.where(bad, t / 2, t)
        e, u, f, z, l = e + t * de, u + t * du, fn, zn, ln
    return f


def moments_held(x, n, mean, sd):
    """Mean held, and SD held: grid over the slant up to 4000 n, concave in the one remaining parameter."""
    out = [[], []]
    grid = np.sinh(np.arange(0, np.log(4000.0 * n), 0.25))
    for sign in (1, -1):
        eta, xi, rows = 1 / np.sqrt(((x - mean) ** 2).mean(1)), x.mean(1), [[], []]
        for a in sign * grid:
            d = a / np.hypot(1, a)
            y, om = x - mean, sd / np.sqrt(1 - B * B * d * d)

            def with_mean(e):
                z = e[:, None] * y + B * d
                l = log_ndtr(a * z)
                q = mills(a * z, l)
                return (n * np.log(e) - (z * z).sum(1) / 2 + l.sum(1), n / e + ((a * q - z) * y).sum(1),
                        n / e**2 + ((1 + a * a * q * (a * z + q)) * y * y).sum(1))

            def with_sd(t):
                z = (x - t[:, None]) / om
                l = log_ndtr(a * z)
                q = mills(a * z, l)
                return (-n * np.log(om) - (z * z).sum(1) / 2 + l.sum(1), (z - a * q).sum(1) / om,
                        (1 + a * a * q * (a * z + q)).sum(1) / om**2)

            v, eta = newton(with_mean, eta, 0.0, np.inf)
            rows[0].append(v)
            v, xi = newton(with_sd, xi, -np.inf, np.inf)
            rows[1].append(v)
        for o, r in zip(out, rows):
            o.append(np.array(r))
    return [peak(np.concatenate([o[1][:0:-1], o[0]])) for o in out]


def finite(job):
    """Full fits at xi = 0, omega = 1. All five statistics."""
    n, a, reps, seed = job
    rng = np.random.default_rng(seed)
    d = 1.0 if np.isinf(a) else a / np.hypot(1, a)
    x = d * np.abs(rng.standard_normal((reps, n))) + np.sqrt(1 - d * d) * rng.standard_normal((reps, n))
    w = np.ones_like(x)
    full, omega = scan(x, w, n)
    xi = -n / 2 * np.log((x * x).mean(1)) - n / 2 + knee(x, w)
    null = [xi, slant_held(x, n, a), omega, *moments_held(x, n, B * d, np.sqrt(1 - (B * d) ** 2))]
    return (f"n={n}", a), np.array([2 * (full - v) for v in null])


def near_normal(job):
    """n = 1000 near the normal: data rounded to cells of width h, much less than the sampling error.
    The true t satisfies sqrt(n) t^2 / 2 = tau. Statistics for xi and omega."""
    n, tau, h, reps, seed = job
    rng = np.random.default_rng(seed)
    t = np.sqrt(2 * tau / np.sqrt(n))
    a = t / np.sqrt(B * B - (1 - B * B) * t * t)
    x = h * (np.arange(-round(8 / h), round(8 / h)) + 0.5)  # xi = 0, omega = 1
    p = np.exp(-x * x / 2 + log_ndtr(a * x))
    w = rng.multinomial(n, p / p.sum(), size=reps).astype(float)
    keep = w.sum(0) > 0
    x, w = x[keep][None, :], w[:, keep]
    full, omega = scan(x, w, n)
    xi = -n / 2 * np.log((w * x * x).sum(1) / n) - n / 2 + knee(x, w)
    return (f"n={n:.0e}", tau), np.array([2 * (full - xi), np.full(reps, np.nan), 2 * (full - omega)])


def analytic():
    for t in (0.02, 0.1, 0.5):  # information for (mean, sd, skewness), from the smooth chart
        def logf(x, m, s, t):
            y = (x - m) / s
            z = (y + t) / np.sqrt(1 + t * t)
            return -np.log(s * np.sqrt(1 + t * t)) - z * z / 2 + log_ndtr(t * z / np.sqrt(B * B - (1 - B * B) * t * t))

        x, e = np.linspace(-9, 9, 6001), 1e-4
        g = [(logf(x, e, 1, t) - logf(x, -e, 1, t)) / (2 * e), (logf(x, 0, 1 + e, t) - logf(x, 0, 1 - e, t)) / (2 * e),
             (logf(x, 0, 1, t + e) - logf(x, 0, 1, t - e)) / (2 * e) / (3 * K3 * t * t)]
        f = np.exp(logf(x, 0, 1, t)) * 2 / np.sqrt(2 * np.pi)
        info = np.array([[np.trapezoid(f * a * b, x) for a in g] for b in g])
        print(f"information for (mean, SD, skewness) at t = {t}:", np.round(info, 3).tolist())
    gap = [quad(lambda x: -log_ndtr((x - q) / (1 - abs(q))), 0, 1)[0] +
           quad(lambda x: -log_ndtr((x - q) / (1 - abs(q))), 1, np.inf)[0] - q for q in np.linspace(-0.995, 0.995, 200)]
    print(f"confinement: J(q) - q is at least {min(gap):.3f} on the unit sphere")
    tail = lambda c: chi2.sf(c, 1) / 2 + chi2.sf(c, 2) / 2
    print(f"omega at a normal truth: size of 3.84 is {100*tail(chi2.isf(.05, 1)):.2f}%, cutoff {brentq(lambda c: tail(c) - .05, 3, 7):.3f}")


def long_table():
    """95 percent quantiles of the limit laws for xi and alpha, 15000 samples per mu."""
    mus = (0.0, 0.5, 1.0, 1.5, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0)
    with ProcessPoolExecutor(4) as pool:
        for mu in mus:
            d = np.concatenate([v for _, v in pool.map(limit, [(mu, 1000, (4, int(2 * mu), s)) for s in range(15)])], 1)
            print(f"mu {mu:4.1f}  xi {np.quantile(d[0], .95):5.2f}  alpha {np.quantile(d[1], .95):5.2f}", flush=True)


if __name__ == "__main__":
    if "--long" in sys.argv:
        long_table()
        sys.exit()
    analytic()
    jobs = [(limit, (m, 1000, (1, int(m), s))) for m in (0.0, 2.0, 5.0, 8.0) for s in range(2)]
    jobs += [(finite, (n, a, 500, (2, n, i, s))) for i, (n, a) in enumerate(
        ((20, 0.0), (100, 0.0), (100, 10.0), (100, 16.0), (100, np.inf))) for s in range(2)]
    jobs += [(near_normal, (1000, tau, 0.05, 500, (3, i, s))) for i, tau in enumerate((0.0, 1.0)) for s in range(2)]
    cells = {}
    with ProcessPoolExecutor(4) as pool:
        for run in [pool.submit(f, job) for f, job in jobs]:
            key, d = run.result()
            cells.setdefault(key, []).append(d)
    print("rejection at 3.84 and 5.99 in percent, 95% quantile: xi | alpha | omega | mean | SD")
    for (name, value), runs in cells.items():
        d = np.concatenate(runs, 1)
        print(f"{name:7s} {value:5.1f}" + "".join(
            f" | {100*np.mean(v > 3.841):5.1f} {100*np.mean(v > 5.991):5.1f} {np.quantile(v, .95):5.2f}"
            if np.isfinite(v[0]) else " |" + " " * 18 for v in d) + f"   lowest {np.nanmin(d):.3f}")
