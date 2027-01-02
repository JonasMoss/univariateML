"""Checks for count-cutoffs (counts.md). Needs numpy and scipy; about a minute on four cores.
1. Smallest valid cutoffs of one-parameter count families by exact sums at the jump points.
2. The rare-count limit of the negative binomial by exact sums, its corner, and the limit of rare twos.
3. Full fits at finite n (separate code). Options: part numbers, for example `check_count_cutoffs.py 2 3`."""
import sys
from math import comb
from multiprocessing import Pool

import numpy as np
from scipy.special import expit, gammaln, xlogy, zeta
from scipy.stats import binom, nbinom, poisson

CHI1, CHI2 = 3.841459, 5.991465
h = lambda k, m: 2 * (xlogy(k, k) - xlogy(k, m) - k + m)


def bis(f, a, b, it=55):
    """Vector bisection for the switch of f from False (at a) to True (at b)."""
    for _ in range(it):
        z = (a + b) / 2
        g = f(z)
        a, b = np.where(g, a, z), np.where(g, z, b)
    return b


# ---- 1. one-parameter families: T has log-weights lw on sorted atoms, log-likelihood ll(z, T), z increasing in the mean
def czeta(s, M=30):
    k = np.arange(1, M)[:, None]
    o = (k**(-s)).sum(0) + M**(1 - s) / (s - 1) + .5 * M**(-s) + s / 12 * M**(-s - 1)
    return o - s * (s + 1) * (s + 2) / 720 * M**(-s - 3) + s * (s + 1) * (s + 2) * (s + 3) * (s + 4) / 30240 * M**(-s - 5)


EULER = np.array([sum(comb(11, j) for j in range(max(0, k - 40), 12)) / 2**11 for k in range(52)])


def upper(phi, t):
    """P(T > t) from the Laplace transform phi, for t far out where T is nearly continuous (Euler inversion)."""
    w = (18.4 + 2j * np.pi * np.arange(52)) / (2 * t)
    g = ((1 - phi(w)) / w).real
    return np.exp(9.2) / t * (g[0] / 2 + (g[1:] * EULER[1:] * (-1.)**np.arange(1, 52)).sum())


class Poisson:
    lo, hi = -14., 7.
    def __init__(s, n): s.T = np.arange(400.); s.lw = -gammaln(s.T + 1)
    ll = lambda s, z, T: T * z - np.exp(z)
    mean = lambda s, z: np.exp(z)
    up = lambda s, z, u: poisson.sf(np.ceil(u) - 1, np.exp(z))


class Binomial:
    """n is the total number of trials."""
    lo, hi = -40., 40.
    def __init__(s, n): s.n = n; s.T = np.arange(n + 1.); s.lw = gammaln(n + 1) - gammaln(s.T + 1) - gammaln(n - s.T + 1)
    ll = lambda s, z, T: T * z - s.n * np.logaddexp(0, z)
    mean = lambda s, z: s.n * expit(z)
    up = lambda s, z, u: 0.


class NegBin:
    """n is the total size; n = 1, 2, ... is the geometric."""
    hi = 20.
    def __init__(s, n): s.n = n; s.lo = -np.log(1e4 * n); s.T = np.arange(2000.); s.lw = gammaln(s.T + n) - gammaln(n) - gammaln(s.T + 1)
    ll = lambda s, z, T: T * z - (s.n + T) * np.logaddexp(0, z)
    mean = lambda s, z: s.n * np.exp(z)
    up = lambda s, z, u: nbinom.sf(np.ceil(u) - 1, s.n, expit(-z))


class Logarithmic:
    hi = 150.
    def __init__(s, n):
        s.n = n; s.lo = -np.log(np.log(1e4 * n)); S = 2000 + 2 * n
        b = np.zeros(n + 1); b[0] = 1; w = np.zeros(S + 1); r = np.arange(1, n + 1)
        for k in range(S):
            v = b * k; v[1:] += r * b[:-1]; b = v / (k + 1); w[k + 1] = b[n]
        s.T = np.arange(n, S + 1.); s.lw = np.log(w[n:])
    L = lambda s, z: -np.log(-np.expm1(-np.exp(-z)))
    ll = lambda s, z, T: -np.exp(-z) * T - s.n * np.log(s.L(z))
    mean = lambda s, z: s.n * np.exp(-np.exp(-z)) / (-np.expm1(-np.exp(-z)) * s.L(z))
    def up(s, z, u):
        phi = lambda w: (np.log(-np.expm1(-np.exp(-z) - w)) / -s.L(z))**s.n * np.sinh(w / 2) / (w / 2)
        return upper(phi, np.ceil(u) - .5)


class Zeta:
    """T is the sum of the logs, so exp(T) is the product, whose weights are the n-fold divisor function."""
    hi = 9.
    def __init__(s, n, M=12000):
        s.n = n; s.lo = -np.log(np.log2(1e4 * n)); ld = np.zeros(M + 1); sv = np.ones(M + 1, bool)
        for p in range(2, M + 1):
            if sv[p]:
                sv[2 * p::p] = False; pk, k = p, 1
                while pk <= M: ld[pk::pk] += np.log((n - 1 + k) / k); pk *= p; k += 1
        s.T = np.log(np.arange(1, M + 1.)); s.lw = ld[1:]
    e = lambda s, z: 1 + np.exp(-z)
    ll = lambda s, z, T: -s.e(z) * T - s.n * np.log(zeta(s.e(z)))
    def mean(s, z): d = 1e-5 * np.exp(-z); return -s.n * (np.log(zeta(s.e(z) + d)) - np.log(zeta(s.e(z) - d))) / (2 * d)
    up = lambda s, z, u: upper(lambda w: (czeta(s.e(z) + w) / zeta(s.e(z)))**s.n, u)


class Fam:
    def __init__(s, f, J=250):
        s.f = f; T = f.T; s.J = min(J, len(T)); N = len(T)
        s.zh = bis(lambda z: f.mean(z) >= T, np.full(N, f.lo), np.full(N, f.hi)); s.sup = f.ll(s.zh, T)
        s.sup[0] = 0.; s.zh[0] = f.lo
        if isinstance(f, Binomial): s.sup[-1] = 0.

    def size(s, c):
        """Largest one-sided limit of P(D > c) at the truths where one of the first J atoms has D = c."""
        f = s.f; best = (0, 0)
        for end in (f.hi, f.lo):
            I = np.arange(s.J); I = I[2 * (s.sup[I] - f.ll(np.full(s.J, end), f.T[I])) > c]
            b = bis(lambda z: 2 * (s.sup[I] - f.ll(z, f.T[I])) > c, s.zh[I], np.full(len(I), end))
            for e in b:
                l = f.ll(e, f.T); p = np.exp(l + f.lw); r = 2 * (s.sup - l) >= c - 1e-8
                P = p[r].sum(); miss = 1 - p.sum()
                if miss > 1e-8 and r[-1] and f.T[-1] > f.mean(e): P += miss
                elif miss > 1e-8:  # the upper rejection edge lies beyond the table
                    g = lambda z: 2 * (f.ll(z, f.mean(z)) - f.ll(e, f.mean(z))) >= c
                    q = e
                    while not g(q) and q < e + 50: q += .5
                    P += f.up(e, f.mean(bis(g, np.array([e]), np.array([q]))[0]))
                if P > best[0]: best = (P, f.mean(e))
        return best

    def cstar(s, lo=5.95, hi=7.38, it=14):
        for _ in range(it):
            m = (lo + hi) / 2
            lo, hi = (m, hi) if s.size(m)[0] > .05 else (lo, m)
        return hi


def one(a):
    F = Fam(a[0](a[1])); c = F.cstar(); s = F.size(CHI1); more = ''
    if a[0] is Zeta:
        F.J = 2000; more = f'; with 2000 atoms the cutoff has size {F.size(c)[0]:.4f}'; F.J = 250
    return f'{a[0].__name__:12s} n={a[1]:<4d} cutoff {c:.3f} (worst mean of T {F.size(c - 2e-4)[1]:.3g}); 3.84 has worst size {s[0]:.4f}' + more


# ---- 2. the rare-count experiment: K ~ Poisson(R log 1/p) positive counts, each logarithmic, with sum T
KM, TMAX = 90, 100000


class Rare:
    def __init__(s):
        nodes = np.unique(np.r_[np.arange(300), np.round(np.geomspace(300, TMAX, 500))]).astype(int)
        u = np.zeros(KM + 1); u[0] = 1; tab = [u]; want = set(nodes.tolist())
        for t in range(TMAX):
            v = u * t; v[1:] += u[:-1]; u = v / (t + 1)
            if t + 1 in want: tab.append(u)
        tab = np.array(tab); g = np.diff(nodes); w = np.zeros(len(nodes))
        w[:-1] += (g + 1) / 2; w[1:] += (g + 1) / 2; w[1:-1] -= 1
        K, T = np.meshgrid(np.arange(KM + 1.), nodes.astype(float)); m = tab > 1e-300
        s.K, s.T, s.lw = K[m], T[m], np.log((tab * w[:, None])[m]); s.F = full(s.K, s.T)
    def prob(s, R, p): return np.exp(R * np.log(p) + xlogy(s.K, R) + xlogy(s.T, 1 - p) + s.lw)


def prof(K, T, R): return xlogy(K, R) - R * np.log1p(T / R) - T * np.log1p(R / np.maximum(T, 1))


def full(K, T):
    R = np.exp(bis(lambda z: K <= np.exp(z) * np.log1p(T / np.exp(z)), np.full(len(K), -60.), np.full(len(K), 40.), 70))
    return np.where(K == 0, 0, np.where(T == K, xlogy(T, T) - T, prof(K, T, R)))


def D_size(K, T, F, R): return np.where(K == 0, 0, 2 * (F - prof(K, T, R)))
def D_prob(K, T, F, p): return np.where(K == 0, 0, 2 * (F - xlogy(K, K / -np.log(p)) + K - T * np.log1p(-p)))
def D_mean(K, T, F, lam):
    f = lambda z: xlogy(K, np.exp(z)) - np.exp(z) * np.log1p(lam / np.exp(z)) - T * np.log1p(np.exp(z) / lam)
    best = np.where(T == K, xlogy(T, lam) - lam, -np.inf); arg = np.zeros(len(K))
    for z in np.linspace(-14, 16, 151):
        v = f(z); arg = np.where(v > best, z, arg); best = np.maximum(best, v)
    a, b = arg - .2, arg + .2
    for _ in range(30):
        c, d = a + .382 * (b - a), a + .618 * (b - a); g = f(c) > f(d); a, b = np.where(g, a, c), np.where(g, d, b)
    return np.where(K == 0, 0, 2 * (F - np.maximum(best, f((a + b) / 2))))


def rare(which):
    E = Rare(); Rs = np.geomspace(.02, 1000, 45); best = {c: 0 for c in (CHI1, CHI2, 6.185)}; total = left = 0
    ps = np.r_[np.geomspace(3e-4, .5, 30), 1 - np.geomspace(.45, .01, 30)]
    for a in {'size': Rs, 'prob': ps, 'mean': np.geomspace(.02, 2000, 45)}[which]:
        D = {'size': D_size, 'prob': D_prob, 'mean': D_mean}[which](E.K, E.T, E.F, a)
        for b in ps if which == 'size' else Rs:
            R, p = (a, b) if which == 'size' else (b, a) if which == 'prob' else (b, b / (a + b))
            P = E.prob(R, p)
            total += 1; left += abs(P.sum() - 1) >= 1e-3
            if abs(P.sum() - 1) < 1e-3:
                for c in best: best[c] = max(best[c], P[D > c].sum())
    return f'rare counts, {which}: worst size on the grid ' + ', '.join(f'{c:.3f}: {100 * v:.1f}%' for c, v in best.items()) + f' ({left} of {total} points left out)'


def corner():
    rng = np.random.default_rng(3); out = []; N = 200000
    def sup(K, a, t):  # sup over R of K log R - R log(1 + exp(a) / R) - R T / exp(a), with t = log T
        mid = np.log(K / np.maximum(a, 1)); lo, hi = mid - 8, mid + 8; g = lambda z: K * z - np.exp(z) * (np.logaddexp(0, a - z) + np.exp(np.minimum(t - a, 600)))
        for _ in range(40):
            c, d = lo + .382 * (hi - lo), lo + .618 * (hi - lo); q = g(c) > g(d); lo, hi = np.where(q, lo, c), np.where(q, d, hi)
        return g((lo + hi) / 2)
    for R, kap in ((.03, 20), (.01, 7), (.01, 40), (.001, 15)):  # the mean; a positive count is geometric with probability p^U
        L = kap / R; K = rng.poisson(kap, N); K = K[K > 0]; t = np.full(len(K), -np.inf); V = np.zeros(len(K))
        for i in range(K.max()):
            m = np.flatnonzero(K > i); U = rng.random(len(m)); V[m] = np.maximum(V[m], U)
            t[m] = np.logaddexp(t[m], np.maximum(U * L + np.log(rng.exponential(size=len(m))), 0))
        D = 2 * (sup(K, t, t) - sup(K, np.full(len(K), np.log(R) + L), t))
        d = (D > CHI2).astype(float) - (-2 * K * np.log(V) > CHI2); lim = .05 * (1 - np.exp(-kap))  # its limit as control variate
        out.append(f'R={R} kappa={kap}: {100 * (lim + d.sum() / N):.2f}% (error {100 * np.sqrt((d * d).sum()) / N:.2f}, heuristic {100 * lim * (1 + R * np.log(R)):.2f})')
    k = np.arange(1, 90.)
    def sup_size(c, N=8001):  # size parameter at the corner: K - 1 ~ Poisson(M), kappa - M ~ Exp(1)
        m = np.linspace(0, 20, N)[1:]; Q = np.r_[1, (poisson.pmf(k[:, None] - 1, m) * (h(k[:, None], m) > c)).sum(0)]
        S = np.zeros(N); e = np.exp(-m[0])
        for i in range(1, N): S[i] = S[i - 1] * e + (1 - e) * (Q[i - 1] + Q[i]) / 2
        return S.max()
    lo, hi = 4., 7.
    for _ in range(12): m = (lo + hi) / 2; lo, hi = (m, hi) if sup_size(m) > .05 else (lo, m)
    return 'corner, mean, size of 5.99: ' + '; '.join(out) + f'\ncorner, size parameter: cutoff {hi:.2f}'


def twos():
    """Rare twos: n huge, n mu large, n mu^2 tiny, T^2 theta / (2 n) near m. Full fits on counts of ones and twos."""
    rng = np.random.default_rng(5); n, lam, out = 1e13, 1e6, []
    for m in (1., 3.05, 3.12):
        th = 2 * m * n / lam**2; J = rng.poisson(m, 20000).astype(float); T = np.round(lam + np.sqrt(lam) * rng.standard_normal(20000))
        def f(t): v = T / n * t; return -T * ((1 + 1 / v) * np.log1p(v) - 1) + J * np.log1p(t)
        V = np.array([f(np.exp(z)) for z in np.linspace(np.log(th) - 12, np.log(th) + 12, 2401)]).max(0)
        Dr = 2 * (np.maximum(V, 0) - f(th)); v0 = lam / n * th
        g = lambda M: -(n * M / v0 + T) * np.log1p(v0) + T * np.log(M * n / T) + T + J * np.log1p(v0 / M)
        G = np.array([g(T / n * (1 + x)) for x in np.linspace(-.01, .01, 2001)]).max(0); Dp = 2 * (np.maximum(V, 0) - G)
        out.append(f'm={m}: size {100 * (Dr > 6).mean():.1f}%, prob {100 * (Dp > 6).mean():.1f}%, Poisson {100 * poisson.pmf(np.arange(99), m)[h(np.arange(99.), m) > 6].sum():.1f}%')
    return 'rare twos, rejection at 6: ' + '; '.join(out)


# ---- 3. full fits at finite n
def finite(a):
    n, mu, r = a; p = r / (r + mu); X = np.random.default_rng(1).negative_binomial(r, p, (4000, n))
    X = np.sort(X, 1)[:, ::-1]; X = X[:, :max(1, (X > 0).sum(1).max())].astype(float); T = X.sum(1); xb = T / n; N = len(T)
    def H(r):
        r = np.broadcast_to(r, N)
        return np.where(r > 1e6, (X * (X - 1)).sum(1) / (2 * r), (gammaln(X + r[:, None]) - gammaln(r)[:, None]).sum(1) - T * np.log(r))
    ell = lambda m, r: H(r) + xlogy(T, m) - (n * r + T) * np.log1p(m / r)
    def mx(f, limit):
        Z = np.linspace(-14, 9, 93); V = np.array([f(np.exp(z)) for z in Z]); i = V.argmax(0); a, b = Z[i] - .25, Z[i] + .25
        for _ in range(28):
            c, d = a + .382 * (b - a), a + .618 * (b - a); g = f(np.exp(c)) > f(np.exp(d)); a, b = np.where(g, a, c), np.where(g, d, b)
        return np.maximum(np.maximum(V.max(0), f(np.exp((a + b) / 2))), limit)
    F = mx(lambda r: ell(xb, r), xlogy(T, xb) - T)
    null = (mx(lambda r: ell(mu, r), xlogy(T, mu) - n * mu), ell(xb, r), mx(lambda r: ell(r * (1 - p) / p, r), -np.inf))
    return f'n={n} mean={mu} size={r}: ' + ', '.join(
        f'{w} ' + '/'.join(f'{100 * ((2 * (F - q) > c) & (T > 0)).mean():.1f}' for c in (CHI1, CHI2)) for w, q in zip(('mean', 'size', 'prob'), null)) + ' (% above 3.84/5.99)'


def run(job): return job[0](*job[1:])


if __name__ == '__main__':
    parts = sys.argv[1:] or ['1', '2', '3']; jobs = []
    if '1' in parts: jobs += [(one, (f, n)) for f in (Zeta, Logarithmic, NegBin, Binomial) for n in (1, 5, 20, 100)] + [(one, (Poisson, 1))]
    if '2' in parts: jobs += [(rare, w) for w in ('mean', 'size', 'prob')] + [(corner,), (twos,)]
    if '3' in parts: jobs += [(finite, a) for a in ((200, .05, .005), (200, .5, .005), (200, 40., .0004))]
    with Pool(4) as pool:
        for line in pool.imap(run, jobs): print(line, flush=True)
