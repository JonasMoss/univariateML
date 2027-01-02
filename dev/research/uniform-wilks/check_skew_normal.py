"""Checks for skew-normal.md: three-parameter skew normal over its closed parameter space.

Part 1 tests the two analytic inputs of the proofs, part 2 simulates the limit laws, part 3 maximizes
the full likelihood over the closure at finite n. Under a minute on four idle cores.
--long prints the larger table of limit quantiles instead. --two-piece simulates the edge of the two-piece
families, --any the full-vector cutoff of the skew normal, and --fits makes full fits for snorm and for P(X > x0) in
the skew normal (one core, about a minute each).
"""
import sys
from concurrent.futures import ProcessPoolExecutor

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import gamma, log_ndtr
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
    truth = (w * log_ndtr(u)).sum(1) if mu else 0
    return ("limit", mu), np.array([2 * (full - at(np.zeros(reps))), 2 * (full - alpha), 2 * (full - truth)])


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


def quantile(d, rng):
    return f"{np.quantile(d, .95):5.2f} ({np.std([np.quantile(rng.choice(d, len(d)), .95) for _ in range(50)]):.2f})"


def two_piece(kind, nu, mu, reps, seed):
    """Edge of a two-piece family: l = S - k W - sum over U < S of r((S - U) / W), in units of the edge density.
    r(y) = y^nu for "ged" and that of Student t for "t". The normal is nu = 2 with mu and W times sqrt(2).
    Statistics: mode, xi, both."""
    rng, rows = np.random.default_rng(seed), np.arange(reps)
    if kind == "ged":
        k, r, left = gamma(1 + 1 / nu), lambda y: y**nu, lambda size: rng.gamma(1 / nu, size=size) ** (1 / nu)
    else:
        k = np.sqrt(nu * np.pi) * gamma(nu / 2) / gamma((nu + 1) / 2) / 2
        r, left = lambda y: (nu + 1) / 2 * np.log1p(y * y / nu), lambda size: np.abs(rng.standard_t(nu, size))
    top = 14 + 3 * np.sqrt(mu)
    a, b = rng.poisson(top + 6, reps), rng.poisson(mu * k, reps)
    i, j = np.arange(a.max()), np.arange(b.max() + 1)
    u = np.concatenate([np.where(i < a[:, None], (top + 6) * rng.random((reps, len(i))), 1e9),
                        np.where(j < b[:, None], -mu * left((reps, len(j))), 1e9)], 1)
    first = u.min(1)

    def best_width(s, u):
        z = np.maximum(s[:, :, None] - u[:, None, :], 0)
        if kind == "ged":  # closed form
            return s - (1 + 1 / nu) * k ** (nu / (nu + 1)) * (nu * (z**nu).sum(2)) ** (1 / (nu + 1))
        z, lo = z * z, np.full(s.shape, -30.0)
        hi = np.maximum(np.log((nu + 1) * (z > 0).sum(2) / k + 1e-300), -29)
        x = np.clip(np.log(z.max(2) + 1e-300) / 4 + hi / 2, lo, hi)
        for _ in range(14):  # safeguarded Newton in x = log W
            q = z / (nu * np.exp(2 * x)[:, :, None] + z)
            f, d = k * np.exp(x) - (nu + 1) * q.sum(2), k * np.exp(x) + 2 * (nu + 1) * (q * (1 - q)).sum(2)
            lo, hi = np.where(f < 0, x, lo), np.where(f >= 0, x, hi)
            new = x - f / np.maximum(d, 1e-300)
            x = np.where((new < lo) | (new > hi), (lo + hi) / 2, new)
        return s - k * np.exp(x) - (nu + 1) / 2 * np.log1p(z / (nu * np.exp(2 * x)[:, :, None])).sum(2)

    def true_width(s, u):
        return s - k * mu - r(np.maximum(s[:, :, None] - u[:, None, :], 0) / mu).sum(2)

    def climb(f, s, rounds):
        best = np.full(reps, -np.inf)
        for m in range(rounds):
            v = np.concatenate([f(s[q:q + 200], u[q:q + 200]) for q in range(0, reps, 200)])
            best, i = np.maximum(best, v.max(1)), np.clip(v.argmax(1), 1, s.shape[1] - 2)
            s = s[rows, i - 1][:, None] + (s[rows, i + 1] - s[rows, i - 1])[:, None] * np.linspace(0, 1, 21)
        return best

    start = np.maximum(first, -12 - 4 * mu)[:, None]
    zero = np.zeros((reps, 1))
    mode, truth = best_width(zero, u)[:, 0], np.zeros(reps)
    xi = first
    if mu:
        truth = true_width(zero, u)[:, 0]
        xi = climb(true_width, np.linspace(-3 - 3 * mu, 6 + 3 * mu, 33) + zero, 5)
    full = climb(best_width, start + np.linspace(0, 1, 200)[1:] ** 1.5 * (top - start), 2)
    full = np.maximum.reduce([full, first, mode, xi, truth])
    return 2 * np.array([full - mode, full - xi, full - truth])


def snorm_fit(n, mu, reps, rng):
    """Full fits of the two-piece normal with the mode at 0, right scale 1, left scale rho. Statistics for mode and xi.
    Given the mode, the scales maximize out: the log-likelihood is -1.5 n log(L^(1/3) + R^(1/3)) plus a constant."""
    rho, rows = mu / (n * B), np.arange(reps)
    x = np.abs(rng.standard_normal((reps, n)))
    x = np.sort(np.where(rng.random((reps, n)) < rho / (1 + rho), -rho * x, x), 1)
    sides = lambda c: [(np.maximum(s * (x[:, None, :] - c[:, :, None]), 0) ** 2).sum(2) for s in (-1, 1)]
    free = lambda c: 1.5 * n * np.log(sum(np.cbrt(v) for v in sides(c)) / n ** (1 / 3))
    held = lambda c: n / 2 * np.log((sides(c)[0] / max(rho, 1e-9) ** 2 + sides(c)[1]) / n) + n * np.log(1 + rho)

    def low(f, g):
        c, best = x[:, :1] + g * (x[:, -1:] - x[:, :1]), np.full(reps, np.inf)
        for _ in range(7):
            v = f(c)
            best, i = np.minimum(best, v.min(1)), np.clip(v.argmin(1), 1, c.shape[1] - 2)
            c = c[rows, i - 1][:, None] + (c[rows, i + 1] - c[rows, i - 1])[:, None] * np.linspace(0, 1, 11)
        return best

    g = np.sinh(np.linspace(-7, 7, 241))
    g = np.sort(np.concatenate([(g - g[0]) / (g[-1] - g[0]), np.linspace(0, 1, 160)]))
    full = low(free, g)
    xi = low(held, np.linspace(0, 1, 60)) if mu else n / 2 * np.log(((x - x[:, :1]) ** 2).mean(1))
    return 2 * np.array([free(np.zeros((reps, 1)))[:, 0] - full, xi - full])


def two_piece_table():
    rng = np.random.default_rng(7)
    for kind, nu, mus, reps in (("normal", 2, (0, 2, 4, 6, 8, 9, 10, 11, 12, 16, 40), 24000), ("ged", 1, (5, 6, 7, 8), 16000),
                                ("t", 2, (5, 6, 7), 2500), ("t", 5, (7, 8, 9), 2500)):
        for mu in mus:
            d = two_piece(*(("ged", nu, mu * 2**0.5) if kind == "normal" else (kind, nu, mu)), reps, (5, mu))
            more = [(d[2] + rng.chisquare(f, (8, reps))).ravel() for f in (1, 2)]
            print(f"{kind} {nu}  mu {mu:3d}  mode, xi, both:", *(quantile(v, rng) for v in d),
                  "  any function, 3 and 4 parameters:", *(f"{np.quantile(v, .95):.2f}" for v in more), flush=True)


def log_tail(z, a):
    """log P(Z > z) for the standard skew normal with slant a and large z, by Gauss-Laguerre."""
    g, w = np.polynomial.laguerre.laggauss(60)
    k = 1 + min(a, 0) ** 2
    x = z + g / (k * z)
    return np.log(2 / (k * z * np.sqrt(2 * np.pi))) - k * z * z / 2 + np.log(
        np.sum(w * np.exp(g - x * x / 2 + log_ndtr(a * x) + k * z * z / 2)))


def tail_held(x, w, n, x0):
    """Null fit with P(X > x0) held at its standard normal value: concave in 1/omega for each slant."""
    vals = []
    for sign in (1, -1):
        e, row = np.ones(len(w)), []
        for a in sign * np.concatenate([np.arange(0, 2, 0.1), np.geomspace(2, 500, 25)]):
            s = np.hypot(1, min(a, 0))
            z, y = brentq(lambda z: log_tail(z, a) - log_tail(x0, 0.0), x0 / 2 / s, 2 * x0 / s), x - x0

            def f(e):
                v = e[:, None] * y + z
                l = log_ndtr(a * v)
                q = mills(a * v, l)
                return (n * np.log(e) + (w * (l - v * v / 2)).sum(1), n / e + (w * (a * q - v) * y).sum(1),
                        n / e**2 + (w * (1 + a * a * q * (a * v + q)) * y * y).sum(1))

            v, e = newton(f, e, 0.0, np.inf)
            row.append(v)
        vals.append(row)
    return peak(np.array(vals[1][:0:-1] + vals[0]))


def any_function():
    rng = np.random.default_rng(8)
    for mu in (0.0, 5.0, 6.0, 7.0):
        d = np.concatenate([limit((mu, 1000, (4, int(2 * mu), s)))[1] for s in range(3)], 1)[2]
        print(f"skew normal, mu {mu:4.1f}: location and slant {quantile(d, rng)},  any function "
              f"{np.quantile(d + rng.chisquare(1, (8, len(d))), .95):.2f}", flush=True)


def fits():
    rng = np.random.default_rng(9)
    for mu in (0, 4, 10):
        d = np.concatenate([snorm_fit(200, mu, 100, rng) for _ in range(30)], 1)
        print(f"full snorm fits, n = 200, mu {mu}: mode, xi:", *(quantile(v, rng) for v in d), flush=True)
    for y in (4.0, 6.0, 9.0):  # slope of log P(Y > y) in t at mean 0 and SD 1, against y u^2 / (1 + |u|), u = t y
        g = lambda t: log_tail((y + t) / np.sqrt(1 + t * t), t / np.sqrt(B * B - (1 - B * B) * t * t))
        t = np.array([-0.3, -0.1, -0.03, 0.03, 0.1, 0.3])
        slope = [(g(s + 1e-4) - g(s - 1e-4)) / 2e-4 / (y * (s * y) ** 2 / (1 + abs(s * y))) for s in t]
        print(f"y = {y}: slope ratio at t = {t.tolist()}:", np.round(slope, 2).tolist())
    n, reps, h = 1000, 1000, 0.05
    x = h * (np.arange(-160, 160) + 0.5)
    w = rng.multinomial(n, np.exp(-x * x / 2) / np.exp(-x * x / 2).sum(), size=reps).astype(float)
    x, w = x[w.sum(0) > 0][None, :], w[:, w.sum(0) > 0]
    full, omega = scan(x, w, n)
    print("normal truth, n = 1000: omega", quantile(2 * (full - omega), rng), " P(X > 10 SD)",
          quantile(2 * (full - tail_held(x, w, n, 10.0)), rng))


if __name__ == "__main__":
    for option, run in (("--two-piece", two_piece_table), ("--any", any_function), ("--fits", fits)):
        if option in sys.argv:
            run()
            sys.exit()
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
        d = np.concatenate(runs, 1)[:2 if name == "limit" else 5]
        print(f"{name:7s} {value:5.1f}" + "".join(
            f" | {100*np.mean(v > 3.841):5.1f} {100*np.mean(v > 5.991):5.1f} {np.quantile(v, .95):5.2f}"
            if np.isfinite(v[0]) else " |" + " " * 18 for v in d) + f"   lowest {np.nanmin(d):.3f}")
