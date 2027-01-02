"""Checks for student-t.md. Under a minute on four free cores.

1. Correlations at the faces nu = infinity and nu = 1, and the exact one-face cutoffs.
2. Full fits with nu >= 1, by scoring steps from two starts.
3. Limit law for n*nu0 -> lam: log-uniform points, a location and a width.
4. Full fits with nu >= 1/(n-1) at small nu0, fits with known location, and the collapse without a floor.
Parts 3 and 4 share the search routine and nothing else.
--limit prints the large table of the limit law instead (about six core minutes).
"""
import os
import sys
from multiprocessing import Pool

for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.interpolate import CubicSpline
from scipy.optimize import brentq
from scipy.special import digamma, gammaln
from scipy.stats import chi2, norm
from scipy.stats import t as student

C1, C2 = chi2.ppf(.95, 1), chi2.ppf(.95, 2)


# ---------- 1. faces ----------
def pieces(z2, tau):
    """log density constant, g = log(1 + tau z^2)/tau and their tau derivatives (tau = 1/nu)."""
    tau = np.asarray(tau, float)
    small = tau < 2e-3
    t = np.where(small, .5, tau)
    nu = 1 / t
    c = np.where(small, -.5 * np.log(2 * np.pi) - tau / 4 + tau**3 / 24,
                 gammaln((nu + 1) / 2) - gammaln(nu / 2) - .5 * np.log(nu * np.pi))
    dc = np.where(small, -.25 + tau**2 / 8, -nu * nu * .5 * (digamma((nu + 1) / 2) - digamma(nu / 2) - t))
    q = 1 + tau * z2
    w = tau * z2
    near = w < 1e-3
    g = np.where(near, z2 * (1 - w / 2 + w * w / 3 - w**3 / 4), np.log(q) / np.where(near, 1, tau))
    dg = np.where(near, z2 * z2 * (-.5 + 2 * w / 3 - .75 * w * w), (z2 / q - g) / np.where(near, 1, tau))
    return c, dc, g, dg, q


def scores(z, tau):
    """Score for (mu, log sigma, tau) at sigma = 1, last axis observations."""
    c, dc, g, dg, q = pieces(z * z, tau)
    k = (1 + tau) * z / q
    return np.stack([k, k * z - 1, dc - .5 * g - .5 * (1 + tau) * dg])


def info(tau):
    h = .004
    v = np.arange(-40, 40, h)
    x = np.sinh(v)
    c, _, g, _, _ = pieces(x * x, tau)
    w = np.exp(c - .5 * (1 + tau) * g) * np.cosh(v) * h
    s = scores(x, tau)
    return (s * w) @ s.T


def faces_known():
    print("location known, normal law: correlation and 95% cutoff")
    for p in (.95, .99, .999):
        J, g = np.linalg.inv(info(0)[1:, 1:]), np.array([quantile(p, 0), dquantile(p, 0)])
        r = g @ J[:, 1] / np.sqrt(g @ J @ g * J[1, 1])
        print(f"  q{100 * p:g} rho {r:.3f} cutoff {brentq(lambda c: one_face(r, c) - .05, 3, 5):.3f}")


def quantile(p, tau):
    return norm.ppf(p) if tau == 0 else student.ppf(p, 1 / tau)


def dquantile(p, tau):
    if tau == 0:
        z = norm.ppf(p)
        return (z**3 + z) / 4
    e = 1e-4 * tau
    return (quantile(p, tau + e) - quantile(p, tau - e)) / (2 * e)


def one_face(rho, c):
    """Largest tail probability near one face with correlation rho (Theorem 2, by the angular integral)."""
    f, g = np.arccos(abs(rho)), c / 2
    a = quad(lambda x: np.exp(-g / np.sin(x)**2), 0, f)[0]
    b = quad(lambda x: np.exp(-g / np.sin(f) / np.sin(x)), f, np.pi / 2)[0]
    tail = .5 * chi2.sf(c, 1) + .25 * chi2.sf(c, 2) + (2 * a + b - f * np.exp(-g)) / (2 * np.pi)
    return max(tail, chi2.sf(c, 1))


def rho(grad, tau):
    J = np.linalg.inv(info(tau))
    return grad @ J[:, 2] / np.sqrt(grad @ J @ grad * J[2, 2])


def faces():
    print("one-face correlation with 1/nu, size of 3.84 in percent, 95% cutoff")
    for tau in (0, .5, 1):
        row = [("scale", np.array([0, 1., 0]))]
        row += [(f"q{100 * p:g}", np.array([1, quantile(p, tau), dquantile(p, tau)])) for p in (.75, .9, .95, .99, .999)]
        for name, g in row:
            r = rho(g, tau)
            print(f"  nu={1 / tau if tau else np.inf:<4g} {name:6s} rho {r:6.3f}  {100 * one_face(r, C1):.2f}"
                  f"  {brentq(lambda c: one_face(r, c) - .05, 3, 5):.3f}")


# ---------- 2. full fits with nu >= 1 ----------
GRID = np.linspace(0, 1, 201)


def loglik(x, th):
    z = (x - th[:, :1]) * np.exp(-th[:, 1:2])
    c, _, g, _, _ = pieces(z * z, th[:, 2:])
    return (c - th[:, 1:2] - .5 * (1 + th[:, 2:]) * g).sum(1)


def scoring(x, start, curve, IT, held=False):
    """Maximize over phi (R,k), the last one tau in [0,1]; curve(phi) gives theta and d theta/d phi.

    Steps use the expected information and backtracking; finished samples are dropped.
    """
    phi, out = start.copy(), np.zeros(len(x))
    live = np.arange(len(x))
    th, J = curve(phi)
    f = loglik(x, th)
    for _ in range(60):
        y, p = x[live], phi[live]
        r, e = len(live), np.exp(-th[:, 1])
        s = scores((y - th[:, :1]) * e[:, None], th[:, 2:]).sum(2).T
        s[:, 0] *= e
        i = th[:, 2] * 200
        k = np.minimum(i.astype(int), 199)
        d = np.stack([e, np.ones(r), np.ones(r)], 1)
        I = (IT[k] + (i - k)[:, None, None] * (IT[k + 1] - IT[k])) * x.shape[1] * d[:, :, None] * d[:, None, :]
        g = np.einsum("rik,ri->rk", J, s)
        H = np.einsum("rik,rij,rjl->rkl", J, I, J)
        step = np.linalg.solve(H, g[..., None])[..., 0]
        t, d = p[:, -1], step[:, -1]
        stuck = ((t <= 1e-9) & (d < 0)) | ((t >= 1 - 1e-9) & (d > 0)) | held
        if H.shape[1] > 1:
            step[stuck, :-1] = np.linalg.solve(H[:, :-1, :-1], g[:, :-1, None])[stuck, :, 0]
        step[stuck, -1] = 0
        d = step[:, -1]
        a = np.where(d == 0, 1, np.minimum(1, np.where(d > 0, 1 - t, t) / np.where(d == 0, 1, np.abs(d))))
        gain, todo = np.zeros(r), np.arange(r)
        for _ in range(9):
            new = p[todo] + a[todo, None] * step[todo]
            new[:, -1] = np.clip(new[:, -1], 0, 1)
            tn, Jn = curve(new)
            fn = loglik(y[todo], tn)
            ok = fn > f[todo]
            j = todo[ok]
            gain[j], p[j], f[j], th[j], J[j] = fn[ok] - f[j], new[ok], fn[ok], tn[ok], Jn[ok]
            todo = todo[~ok]
            if not len(todo):
                break
            a[todo] *= .3
        phi[live], out[live] = p, f
        go = (gain > 1e-6) | ((a < 1) & (gain > 0))
        live, f, th, J = live[go], f[go], th[go], J[go]
        if not len(live):
            break
    return out, phi


def restricted(job):
    """Rejection rates of 3.84 at (0, 1, tau0), fits over nu >= 1."""
    n, tau0, reps, seed, IT = job
    rng = np.random.default_rng(seed)
    x = rng.standard_normal((reps, n))
    if tau0:
        x /= np.sqrt(rng.chisquare(1 / tau0, (reps, n)) * tau0)
    R = len(x)
    med = np.median(x, 1)
    mad = np.log(np.median(np.abs(x - med[:, None]), 1))
    E = np.eye(3)
    const = lambda u, A: np.broadcast_to(A, (len(u),) + A.shape).copy()
    ps = (.95, .99)
    tg = np.linspace(0, 1, 401)
    Q = {p: np.array([quantile(p, t) for t in tg]) for p in ps}
    S = {p: CubicSpline(tg, Q[p]) for p in ps}

    def full(u): return u.copy(), const(u, E)
    def mu(u): return np.stack([0 * u[:, 0], u[:, 0], u[:, 1]], 1), const(u, E[:, 1:])
    def sig(u): return np.stack([u[:, 0], 0 * u[:, 0], u[:, 1]], 1), const(u, E[:, [0, 2]])

    def quant(p):
        q0 = S[p](tau0)

        def f(u):
            q, dq, s = S[p](u[:, 1]), S[p](u[:, 1], 1), np.exp(u[:, 0])
            J = np.zeros((len(u), 3, 2))
            J[:, 0, 0], J[:, 0, 1], J[:, 1, 0], J[:, 2, 1] = -s * q, -s * dq, 1, 1
            return np.stack([q0 - s * q, u[:, 0], u[:, 1]], 1), J
        return f

    def best(curve, cols):
        out = []
        for t in (.03, .6):
            s = np.stack([med, mad - np.log(student.ppf(.75, 1 / t)), np.full(R, t)], 1)
            out.append(scoring(x, s[:, cols], curve, IT))
        return np.maximum(out[0][0], out[1][0]), np.abs(out[0][0] - out[1][0]) > 1e-3

    F, two = best(full, [0, 1, 2])
    D = {"mu": best(mu, [1, 2])[0], "sigma": best(sig, [0, 2])[0]}
    for p in ps:
        D[f"q{100 * p:g}"] = best(quant(p), [1, 2])[0]
    start = np.stack([med, mad, np.full(R, tau0)], 1)
    D["nu"] = scoring(x, start, full, IT, held=True)[0]
    if tau0 < .5:
        def sd(u):  # log SD = log sigma - log(1 - 2 tau)/2 held; coordinate tau in [0, 1/2)
            t = np.minimum(u[:, 1], .4999)
            J = np.zeros((len(u), 3, 2)); J[:, 0, 0] = 1; J[:, 1, 1] = -1 / (1 - 2 * t); J[:, 2, 1] = 1
            return np.stack([u[:, 0], .5 * np.log((1 - 2 * t) / (1 - 2 * tau0)), t], 1), J
        out = []
        for t in (.03, .3):
            out.append(scoring(x, np.stack([med, np.full(R, t)], 1), sd, IT)[0])
        D["SD"] = np.maximum(*out)
    D = {k: 2 * (F - v) for k, v in D.items()}
    return n, tau0, {k: 100 * np.mean(v > C1) for k, v in D.items()}, min(v.min() for v in D.values()), two.mean()


# ---------- 3, 4. small nu; w = sigma sqrt(nu) ----------
LN = np.linspace(-12, 9, 4001)  # log nu
NU = np.exp(LN)
LK = gammaln((NU + 1) / 2) - gammaln(NU / 2) - .5 * np.log(np.pi)  # density k w^nu/(w^2+d^2)^((nu+1)/2)
SLOPE = .5 * (digamma((NU + 1) / 2) - digamma(NU / 2))  # decreasing in nu


def best_nu(a, floor):
    """Maximizer over nu >= floor of log k(nu) - nu a, for a > 0."""
    return np.maximum(np.exp(np.interp(-np.maximum(a, 1e-9), -SLOPE, LN)), floor)


def logk(nu):
    return gammaln((nu + 1) / 2) - gammaln(nu / 2) - .5 * np.log(np.pi)


class Full:
    """Log-likelihood of n observations, nu >= floor maximized out or tied to w."""

    def __init__(self, x, floor, far=0):
        self.x, self.n, self.floor, self.far = x, len(x), floor, far  # far: sum of log|x| beyond the cap

    def A(self, m, lw):
        return self.far + .5 * np.log(np.exp(2 * lw)[..., None] + (self.x - m[..., None])**2).sum(-1)

    def free(self, m, lw):
        A = self.A(m, lw)
        a = A / self.n - lw
        nu = best_nu(a, self.floor)
        return self.n * (logk(nu) - nu * a) - A

    def unit(self, m, ln):  # sigma = 1, so w = sqrt(nu)
        nu = np.maximum(np.exp(ln), self.floor)
        A = self.A(m, .5 * np.log(nu))
        return self.n * (logk(nu) + nu * .5 * np.log(nu)) - (nu + 1) * A


class Limit:
    """lam log w - sum log{(w^2+(u-m)^2)/(1+u^2)}/2."""

    def __init__(self, x, lam):
        self.x, self.lam, self.base = x, lam, .5 * np.log1p(x * x).sum()

    def free(self, m, lw):
        return self.lam * lw - .5 * np.log(np.exp(2 * lw)[..., None] + (self.x - m[..., None])**2).sum(-1) + self.base


def climb(f, p, scale, move, keep=6, rounds=14):
    """Improve the best of the starts p (S,2) by a shrinking 3x3 (or 1x3) pattern in both coordinates."""
    v = f(p[:, 0], p[:, 1])
    i = np.argsort(-v)[:keep]
    p, v = p[i].copy(), v[i]
    h = np.ones(len(p))
    a, b = [g.ravel() for g in np.meshgrid(*[(-1, 0, 1) if s else (0,) for s in move])]
    for _ in range(rounds * 3):
        q0 = p[:, :1] + scale(p)[:, None] * h[:, None] * a * move[0]
        q1 = p[:, 1:] + h[:, None] * b * move[1]
        w = f(q0, q1)
        j, r = w.argmax(1), np.arange(len(p))
        better = w[r, j] > v + 1e-12
        p[better] = np.stack([q0[r, j], q1[r, j]], 1)[better]
        v = np.maximum(v, w[r, j])
        h = np.where(better, h, h * .4)
        if h.max() < 1e-4:
            break
    return v.max()


def starts(x, cut):
    x = np.sort(x)
    c = x[np.abs(x) < cut]
    c = np.concatenate([c, (c[1:] + c[:-1]) / 2])
    d = np.sort(np.abs(c[:, None] - x), 1)
    d = d[:, [k for k in (0, 1, 2, 3, 4, 6, 9, 14, 22, 35) if k < len(x)]]
    d = np.concatenate([np.maximum(d, 1e-9), np.maximum(d[:, 1:], 1e-9) * .4], 1)
    return np.stack([np.repeat(c, d.shape[1]), np.log(d).ravel()], 1)


def w_of(p):
    return np.exp(p[:, 1])


def statistics(x, model, nu=None, cut=1e4, centred=False):
    """D for the location, D for the scale, and D for the scale when the location is known."""
    g = np.arange(-6, 16, .3)
    if centred:
        g = np.log(np.abs(x))
    zero = climb(model.free, np.stack([0 * g, g], 1), w_of, (0, .3))
    full = zero if centred else climb(model.free, starts(x, cut), w_of, (.5, .5))
    m = np.sinh(np.arange(-5, 5.01, .1))
    obs = x[np.abs(x) < cut]  # with the width held there can be a peak of that width at any observation
    if nu is None:
        m = np.concatenate([m, obs, obs - .7, obs + .7])
        unit = climb(model.free, np.stack([m, 0 * m], 1), lambda p: np.minimum(.1 * np.sqrt(1 + p[:, 0]**2), .5), (1, 0), keep=12)
        one = float(model.free(np.zeros(1), np.zeros(1))[0])
    else:
        l0 = np.log(nu)
        s = np.sqrt(np.exp(l0))
        m2, l2 = np.meshgrid(np.concatenate([m * s, obs, obs - .7 * s, obs + .7 * s]), l0 + np.arange(-3, 3.1, .5) / np.sqrt(len(x)) * 1.2)
        sc = lambda p: np.minimum(.1 * np.sqrt(s * s + p[:, 0]**2), .5 * s)
        unit = climb(model.unit, np.stack([m2.ravel(), l2.ravel()], 1), sc, (1, .5 / np.sqrt(len(x))), keep=12)
        z = l0 + np.linspace(-4, 4, 33) / np.sqrt(len(x)) * 1.2
        one = climb(model.unit, np.stack([0 * z, z], 1), sc, (0, .25 / np.sqrt(len(x))))
    full = max(full, zero, unit)
    zero = max(zero, one)
    return 2 * (full - zero), 2 * (full - unit), 2 * (zero - one)


def limit(job):
    lam, reps, seed = job
    rng, out = np.random.default_rng(seed), []
    for _ in range(reps):
        v = rng.uniform(-12, 12, rng.poisson(12 * lam))
        out.append(statistics(np.sinh(v), Limit(np.sinh(v), lam)))
    return np.array(out)


def small(job):
    n, lam, reps, seed, centred = job
    nu = lam / n
    rng, out = np.random.default_rng(seed), []
    for _ in range(reps):
        # log chi-square with a tiny shape: log G(a) = log G(a+1) + log(U)/a
        a = nu / 2
        lc = np.log(2 * rng.gamma(a + 1, size=n)) + np.log(rng.random(n)) / a
        z = rng.standard_normal(n)
        lx = np.log(np.abs(z)) + .5 * (np.log(nu) - lc)
        x = np.sign(z) * np.exp(np.minimum(lx, 300))
        out.append(statistics(x, Full(x, 1e-5 if centred else 1 / (n - 1), np.maximum(lx - 300, 0).sum()), nu, centred=centred))
    return np.array(out)


def collapse():
    x = np.random.default_rng(1).standard_normal(10)
    n, lw = len(x), np.array([-5., -50, -500])
    print(f"n = {n} normal observations, location at one of them, log-likelihood at log width -5, -50, -500")
    for c in (.5, 1, 2):
        nu = c / (n - 1)
        A = .5 * np.logaddexp(2 * lw[:, None], 2 * np.log(np.maximum(np.abs(x - x[0]), 1e-300))).sum(1)
        print(f"  nu = {c}/(n-1):", np.round(n * logk(nu) + n * nu * lw - (1 + nu) * A, 1))


def line(d):
    return "  ".join(f"{100 * np.mean(c > C1):5.1f} {100 * np.mean(c > C2):5.1f} {np.quantile(c, .95):5.2f}" for c in d.T)


if __name__ == "__main__":
    if "--limit" in sys.argv:
        with Pool(4) as pool:
            for lam in (1.0001, 1.2, 1.5, 2, 3, 5, 12, 40):
                d = np.concatenate(pool.map(limit, [(lam, 500, (7, int(100 * lam), s)) for s in range(20 if lam < 10 else 4)], 1))
                print(f"lam={lam}:", line(d[:, :2]), f"(min {d.min():.0e})", flush=True)
        sys.exit()
    faces()
    faces_known()
    collapse()
    IT = np.array([info(t) for t in GRID])
    a = [(n, t, 2000, 1, IT) for n, t in ((200, 0), (200, .05), (200, .2), (200, 1))]
    lams = (1.05, 1.5, 3, 8)
    b = [(lam, 2000, s) for lam in lams for s in (1, 2)]
    c = [(100, lam, 600, s, False) for lam in lams for s in (1, 2)]
    with Pool(4) as pool:
        ra, rb, rc = pool.map_async(restricted, a, 1), pool.map_async(limit, b, 1), pool.map_async(small, c, 1)
        rd = pool.apply_async(small, ((20, .5, 2000, 5, True),))
        print("nu >= 1: percent rejected by 3.84 at (0, 1, 1/tau0)")
        for n, t, r, low, two in ra.get():
            print(f"  n={n} tau0={t}", {k: round(float(v), 1) for k, v in r.items()}, f"min D {low:.0e}, two peaks {two:.3f}")
        print("percent rejected by 3.84, by 5.99, 95% quantile: location; scale")
        for name, res in (("limit", rb.get()), ("n=100", rc.get())):
            for i, lam in enumerate(lams):
                d = np.concatenate(res[2 * i:2 * i + 2])
                print(f"  {name} lam={lam}:", line(d[:, :2]), f"(min {d.min():.0e})")
        print("known location, n=20, n nu0=.5, scale:", line(rd.get()[:, 2:]))
