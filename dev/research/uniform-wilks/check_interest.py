"""Checks for interest.md and gompertz.md: correlations of functions at an edge, tangent nulls, simulated
coverage for the Gompertz family over its whole parameter space, and functions of the gamma in its corner. Needs numpy and scipy; about a minute on four cores.
"""
import multiprocessing
import sys

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import exp1, gammaln
from scipy.stats import chi2, gamma, norm

from survey import at_edge, line

C = 3.8415


# ---- correlation of a function with the distance to an edge ----
def table(name, x, w, S, rows):
    """S: scores with the edge coordinate last. rows: label and function w with interest E w (or an indicator)."""
    S = S - (S @ w)[:, None]
    I = (S * w) @ S.T
    V = np.linalg.inv(I)
    for label, f in rows:
        a = S @ (w * f)
        r = a @ V[-1] / np.sqrt(a @ V @ a * V[-1, -1])
        print(f'  {name:<22} {label:<16} rho {r:+.3f}  size of 3.84 {max(at_edge(r, C), .05):.4f}')


def correlations():
    print('functions at an edge')
    ps = (.01, .1, .5, .9, .99, .999)
    for p in ps:
        t = -np.log1p(-p)
        r = (1 - t / 2) / np.hypot(1, 1 - t / 2)
        print(f"  {'gompertz -> exp':<22} {f'quantile {p}':<16} rho {r:+.3f}  size of 3.84 {max(at_edge(r, C), .05):.4f}")
    # indicator edges are placed on panel ends, so quadrature is exact
    def nodes(cuts):
        g = [line(a, b, 20) for a, b in zip(cuts[:-1], cuts[1:])]
        return np.concatenate([u for u, _ in g]), np.concatenate([v for _, v in g])
    q = norm.ppf(ps)
    x, w = nodes([-12, *q, 12])
    w = w * norm.pdf(x)
    table('t -> normal', x, w, np.array([x, x**2 - 1, (x**4 - 2 * x**2 - 1) / 4]),
          [('mean', x), ('E x^2', x**2)] + [(f'quantile {p}', (x < c) * -1.) for p, c in zip(ps, q)])
    for k in (1., 5.):                          # beta prime with second shape 1/b: score x^2/2 - (k+1) x + const
        q = gamma.ppf(ps, k)
        x, w = nodes([1e-12, *q, 120])
        w = w * gamma.pdf(x, k)
        table(f'betapr -> gamma({k:.0f})', x, w, np.array([np.log(x), x, x**2 / 2]),
              [('mean', x), ('E log x', np.log(x))] + [(f'quantile {p}', (x < c) * -1.) for p, c in zip(ps, q)])


def near_critical():
    """Gompertz, P(s < X < t) at exponential truths with rate exp(e) times the critical rate: rho tends to one."""
    s = .5
    t = brentq(lambda v: v * np.exp(-v) - s * np.exp(-s), 1.01, 10)
    V = np.linalg.inv([[1., 1], [1, 2]])
    for e in (.2, .1, .03, .01):
        u = np.exp(e) * np.array([s, t])        # unit rate after scaling; cumulative hazard a (x + b x^2 / 2)
        g = np.array([np.diff(-u * np.exp(-u))[0] * -1, np.diff(-u**2 / 2 * np.exp(-u))[0] * -1])
        r = g @ V[1] / np.sqrt(g @ V @ g * V[1, 1])
        print(f'  P({s} < X < {t:.3f}), log rate {e}: rho {r:+.3f}  size of 3.84 {at_edge(r, C):.4f}')


def tangent():
    """Half-plane b >= 0, truth at the end of the null {b = 0, 0 <= eta <= e}: a level set that bends out of the model."""
    G = np.random.default_rng(3).standard_normal((2000000, 2))
    print('null bending out of the model, length e: size of 3.84, 4.23, 5.99')
    for e in (0, .5, 1, 2):
        D = G[:, 0]**2 + np.minimum(G[:, 1], 0)**2 + np.maximum(G[:, 1] - e, 0)**2 - np.minimum(G[:, 0], 0)**2
        print(f'  e={e:<4}', *(f'{(D > c).mean():.4f}' for c in (C, 4.2306, 5.9915)))
    print(f'two faces, null a point: size of 6.2514 is {(chi2.sf(6.2514, 2) + chi2.sf(6.2514, 3)) / 2:.4f}')
    print('null a circle of radius r around a critical point: size of 3.84')
    for r in (0, .5, 1, 2, 4, 8):
        D = (np.hypot(G[:, 0] + r, G[:, 1]) - r)**2
        print(f'  r={r:<4} {(D > C).mean():.4f}')


# ---- Gompertz, hazard a exp(b x), with b >= 0 and xi = b / a ----
def cum(x, b):
    with np.errstate(over='ignore'):
        return np.where(b[:, None] > 0, np.expm1(b[:, None] * x) / np.where(b > 0, b, 1)[:, None], x).sum(1)


def ll(x, sx, a, b):
    with np.errstate(all='ignore'):
        v = x.shape[1] * np.log(a) + b * sx - a * cum(x, b)
    return np.where(np.isfinite(v), v, -np.inf)


def mean1(xi):                                  # a * mean
    z = 1 / np.maximum(xi, 1e-300)
    s = 1 / np.maximum(z, 1)
    asym = 1 - s + 2 * s**2 - 6 * s**3 + 24 * s**4 - 120 * s**5
    with np.errstate(all='ignore'):
        return np.where(z > 300, asym, z * np.exp(np.minimum(z, 300)) * exp1(np.minimum(z, 300)))


def maximize(f, lo, hi, B, grid=33, steps=30):
    u = np.linspace(lo, hi, grid)
    V = np.array([f(np.full(B, v)) for v in u])
    i = V.argmax(0)
    a, b = u[np.maximum(i - 1, 0)], u[np.minimum(i + 1, grid - 1)]
    g = (np.sqrt(5) - 1) / 2
    c, d = b - g * (b - a), a + g * (b - a)
    fc, fd = f(c), f(d)
    best = np.maximum(V.max(0), np.maximum(fc, fd))
    for _ in range(steps):
        left = fc > fd
        a, b = np.where(left, a, c), np.where(left, d, b)
        c2, d2 = b - g * (b - a), a + g * (b - a)
        new = f(np.where(left, c2, d2))
        fc, fd = np.where(left, new, fd), np.where(left, fc, new)
        c, d = c2, d2
        best = np.maximum(best, new)
    return best


def job(arg):
    xi, n, B, seed = arg
    rng = np.random.default_rng(seed)
    W = rng.exponential(size=(B, n))
    x = np.log1p(xi * W) / xi if xi > 0 else W
    m = mean1(np.array([xi]))[0]
    x /= m                                      # true mean one
    a0, b0 = m, xi * m
    sx = x.sum(1)
    top = 40 if xi < 1 else 4 * b0 + 10         # search range for b = top * u^2
    zero = np.zeros(B)
    full = maximize(lambda u: ll(x, sx, n / cum(x, top * u * u), top * u * u), 0, 1, B)
    on = lambda g: maximize(lambda u: ll(x, sx, *g(u)), 0, 1, B)
    out = {}
    out['a'] = on(lambda u: (zero + a0, top * u * u))
    out['b'] = ll(x, sx, n / cum(x, zero + b0), zero + b0)
    X = 200 * max(xi, 1)                        # nulls indexed by xi = X u^3
    def by_xi(scale):
        def g(u):
            z = X * u**3
            a = scale(z)
            return a, z * a
        return g
    out['mean'] = on(by_xi(mean1))
    for p in (.5, .99):
        t = -np.log1p(-p)
        H = lambda z: np.where(z > 1e-12, np.log1p(z * t) / np.where(z > 1e-12, z, 1), t)
        q = H(np.array([xi]))[0] / a0
        out[f'quantile {p}'] = on(by_xi(lambda z: H(z) / q))
    return np.array([2 * (full - v) for v in out.values()])


# ---- the gamma corner: n a -> 0 ----
def slanted(c, t):
    """P(D > t) in the gamma corner when the null is the line x = -c d; E exponential, Z normal.

    D = (Z - E/c)^2 if E < c (Z + c), else 2 E - 2 c Z - c^2."""
    def given(z):
        edge, s = max(c * (z + c), 0.0), np.sqrt(t)
        low, high = min(max(c * (z - s), 0.0), edge), min(max(c * (z + s), 0.0), edge)
        wall = max(edge, c * z + (c * c + t) / 2, 0.0)
        return norm.pdf(z) * (1 - np.exp(-low) + np.exp(-high) - np.exp(-edge) + np.exp(-wall))
    kinks = sorted({-c, 0.0, np.sqrt(t), -np.sqrt(t), np.sqrt(t) - c, -(c * c + t) / (2 * c)})
    kinks = [-9.0] + [k for k in kinks if -9 < k < 9] + [9.0]
    return sum(quad(given, a, b, epsabs=1e-12)[0] for a, b in zip(kinks, kinks[1:]))


def gamma_fits(c, n=400, lam=.01, reps=40000):
    """Full gamma fits with shape lam/n. Nulls: a quantile, P(X <= x0) = exp(-c/sqrt n), and both parameters.

    The smallest and largest values needed are far below the scale, so P(X <= x) = (x/theta)^a / Gamma(1+a).
    """
    a0, rng = lam / n, np.random.default_rng(5)
    logx = np.log(rng.gamma(a0 + 1, size=(reps, n))) + np.log(rng.random((reps, n))) / a0   # scale one
    top = logx.max(1)
    logmean = top + np.log(np.exp(logx - top[:, None]).mean(1))
    meanlog = logx.mean(1)
    def loglik(a, logscale):
        return n * (a * (meanlog - logscale) - np.exp(np.minimum(logmean - logscale, 600)) - gammaln(a))
    def best(scale_of):                                # maximum over d = sqrt(n) log(a / a0), quasi-concave here
        f = lambda d: (lambda a: loglik(a, scale_of(a)))(a0 * np.exp(d / np.sqrt(n)))
        lo, hi, g = np.full(reps, -9.0), np.full(reps, 9.0), (np.sqrt(5) - 1) / 2
        for _ in range(60):
            p, q = hi - g * (hi - lo), lo + g * (hi - lo)
            left = f(p) > f(q)
            lo, hi = np.where(left, lo, p), np.where(left, q, hi)
        return f((lo + hi) / 2)
    full = best(lambda a: logmean - np.log(a))
    def level(logp):                                   # log scale with P(X <= x0) held at its true value exp(logp)
        logx0 = (logp + gammaln(1 + a0)) / a0
        return lambda a: logx0 - (logp + gammaln(1 + a)) / a
    return [2 * (full - v) for v in (best(level(np.log(.5))), best(level(-c / np.sqrt(n))), loglik(a0, 0.0))]


def slanted_finite(lam, c, size=300000):
    """Cutoff for the null x = -c d / lam when n a tends to lam."""
    rng = np.random.default_rng(11)
    z, logr = rng.standard_normal(size), np.log(rng.gamma(lam + 1, size=size)) + np.log(rng.random(size)) / lam - np.log(lam)
    def null(d):
        v = logr + c * d / lam
        return 2 * z * d - d * d - 2 * lam * (np.expm1(np.minimum(v, 600)) - v)
    lo, hi, g = np.full(size, -12.0), np.full(size, 12.0), (np.sqrt(5) - 1) / 2
    for _ in range(40):
        p, q = hi - g * (hi - lo), lo + g * (hi - lo)
        left = null(p) > null(q)
        lo, hi = np.where(left, lo, p), np.where(left, q, hi)
    return np.quantile(z * z - null((lo + hi) / 2), .95)


def gamma_corner():
    cs = np.exp(np.linspace(np.log(.05), np.log(20), 40))
    cut = [brentq(lambda t: slanted(c, t) - .05, 3, 8) for c in cs]
    j = int(np.argmax(cut))
    print(f"gamma corner, null x = -c d: cutoff {cut[0]:.3f} at c=.05, {cut[-1]:.3f} at c=20, largest {cut[j]:.3f} at c={cs[j]:.2f}")
    print(f"   size of 5.99 there {slanted(cs[j], chi2.ppf(.95, 2)):.4f}")
    print('   null x = -c d / lam at n a = lam, c=1:', *(f'{lam}: {slanted_finite(lam, 1.0):.2f}' for lam in (.01, .1, 1)))
    for name, d in zip(("median", "P(X > x0), c=1", "both parameters"), gamma_fits(1.0)):
        print(f"   full fits n=400, n a=.01, {name:16s} 95% {np.quantile(d, .95):.2f}  size of 3.84 {np.mean(d > 3.8415):.3f}")
    assert 5.99 < max(cut) < 7.81


if __name__ == '__main__':
    correlations()
    gamma_corner()
    near_critical()
    tangent()
    n, B, parts = 200, 2000, 8
    cells = [0, .05, .2, 1, 10, 1000]
    with multiprocessing.Pool(4) as pool:
        out = pool.map(job, [(c, n, B // 2, 100 * i + j) for i, c in enumerate(cells) for j in range(parts)], chunksize=1)
    names = ['a', 'b', 'mean', 'median', '99% quantile']
    print(f'Gompertz coverage of D <= 3.84, n = {n}, {parts * B // 2} replications; min D')
    print('  b/a     ', *(f'{s:>13}' for s in names))
    bad = 0
    for i, c in enumerate(cells):
        D = np.concatenate(out[i * parts:(i + 1) * parts], axis=1)
        print(f'  {c:<8}', *(f'{v:13.4f}' for v in (D <= C).mean(1)), f'   {D.min():.1e}')
        bad += D.min() < -1e-3 or (D <= C).mean(1).min() < .92   # the limit is .95, reached slowly at b = 0
    print('BAD' if bad else 'ok')
    sys.exit(int(bad > 0))
