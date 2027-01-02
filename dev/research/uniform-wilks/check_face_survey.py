"""Checks for the predictions in survey.md and the tallies of faces.csv. About a minute.
With the argument gev it runs only the slower check of the generalized extreme value family, about two minutes.

Each block simulates a prediction that the survey makes without a full proof.
"""
import csv
from collections import Counter
from multiprocessing import Pool
from pathlib import Path
import os
import re
import sys
os.environ.setdefault('OPENBLAS_NUM_THREADS', '1')
import numpy as np
from scipy.optimize import minimize_scalar
from scipy.special import digamma, gammaln
from scipy.stats import norm

rng = np.random.default_rng(20270102)
q95 = lambda d: np.quantile(d, .95)
show = lambda name, d: print(f"{name:42s} 95% {q95(d):5.2f}   size of 3.84 {np.mean(d > 3.841):.3f}   5.99 {np.mean(d > 5.992):.3f}")


def golden(f, a, b, steps=90):
    """Vectorized golden section for concave f, one problem per entry of a."""
    g = (5**.5 - 1) / 2
    for _ in range(steps):
        c, d = b - g * (b - a), a + g * (b - a)
        left = f(c) > f(d)
        a, b = np.where(left, a, c), np.where(left, d, b)
    return f((a + b) / 2)


def inverse_gaussian(n=20, reps=20000):
    """D for the mean is a function of an F(1, n-1) variable, whatever the truth."""
    for lam in (1e-3, 1., 1e3):
        x = rng.wald(1., lam, (reps, n))
        m = x.mean(1)
        V = np.mean((x - m[:, None])**2 / (m[:, None]**2 * x), 1)   # = mean(1/x) - 1/mean(x), without cancellation
        D = n * np.log1p((m - 1)**2 / (m * V))
        show(f"inverse Gaussian mean, lambda/mu={lam:g}, n={n}", D)


def kumaraswamy(mu, n=2000, reps=2000):
    """Theorem 9: a at small b, n b = mu."""
    b0, D = mu / n, []
    grid = np.concatenate([np.linspace(-12, 12, 49), np.geomspace(13, 12 + min(20 / mu, 600), 30)])   # the estimate is of order 1/mu
    for _ in range(reps):
        logv = np.log(rng.random(n)) / b0                 # V = 1 - X^a
        small = logv < -35
        y = np.where(small, np.exp(np.maximum(logv, -700)), -np.log1p(-np.exp(np.maximum(logv, -700))))
        ly = np.where(small, logv, np.log(np.maximum(y, 1e-300)))   # log of -log X
        def prof(t):
            z = np.exp(np.minimum(t + ly, 50))
            l1 = np.where(z < 1e-12, t + ly, np.log(-np.expm1(-np.maximum(z, 1e-300))))
            s = l1.sum()
            b = -n / s if s < 0 else np.inf
            return n * np.log(b) + n * t - z.sum() + (b - 1) * s
        v = [prof(t) for t in grid]
        j = int(np.argmax(v))
        r = minimize_scalar(lambda t: -prof(t), bounds=(grid[max(j - 1, 0)], grid[min(j + 1, len(grid) - 1)]), method='bounded')
        D.append(2 * (max(-r.fun, v[j]) - prof(0.)))
    show(f"Kumaraswamy a, n b={mu:g}", np.maximum(D, 0))


def beta_second_shape(mu, q0, reps=20000):
    """Limit p -> 0, n p = mu: Poisson process mu (1-x)^(q-1)/x dx on (0,1), plus the mass lost from the normalizer.

    l(q) = (q-1) S - mu (psi(q) + gamma) ... from n log B(p,q) = -n log p + n p(psi(q)+gamma) + o(1).
    """
    n = 4000
    S = np.concatenate([np.log1p(-np.minimum(rng.beta(mu / n, q0, (2000, n)), 1 - 1e-16)).sum(1) for _ in range(reps // 2000)])
    # concave in q, so unimodal in log q; the estimate is of order exp(1/mu)
    top = golden(lambda t: np.exp(t) * S + mu * digamma(np.exp(t)), np.full(len(S), -14.), np.full(len(S), 14 + min(20 / mu, 600)))
    show(f"beta second shape, n p={mu:g}, q={q0:g}", 2 * (top - (q0 * S + mu * digamma(q0))))


def double_pareto(w, reps=20000, span=60.):
    """Limit at the Pareto: sup over the left width is explicit, l(S) = S - 2 sqrt(A(S)), maximal at a point."""
    Ds, Dw = [], []
    for _ in range(reps):
        u = np.sort(np.concatenate([rng.uniform(0, span, rng.poisson(span)), -w * rng.exponential(size=rng.poisson(w))]))
        k = np.arange(len(u))
        A = k * u - (np.cumsum(u) - u)
        top = np.max(u - 2 * np.sqrt(np.maximum(A, 0)))
        A0 = -u[u < 0].sum()
        Ds.append(2 * (top + 2 * np.sqrt(A0)))
        Dw.append(2 * (top - (np.max(u - w - A / w) if w > 0 else u[0])))
    show(f"double Pareto scale, left width {w:g}", np.array(Ds))
    show(f"double Pareto minor-side rate, left width {w:g}", np.array(Dw))


def folded_normal(n=100000, reps=2000):
    """sigma at mu = 0: predicted 1/4 + 1/2 chi2_1 + 1/4 chi2_2, cutoff 4.23."""
    e = np.linspace(0, 6, 201)
    c = (e[:-1] + e[1:]) / 2
    p = 2 * np.diff(norm.cdf(e)); p /= p.sum()
    N = rng.multinomial(n, p, reps).astype(float)
    M2 = N @ c**2 / n
    logcosh = lambda z: np.logaddexp(z, -z) - np.log(2)
    # null sigma = 1
    L0 = np.max(np.stack([-n * M2 / 2 - n * m * m / 2 + N @ logcosh(c * m) for m in np.linspace(0, .4, 161)]), 0)
    best = np.full(reps, -np.inf)
    for r in np.linspace(0, .6, 61):               # r = mu / sigma
        s = np.sqrt(M2 / (1 + r * r))               # start; refine sigma by Newton steps on log sigma
        for _ in range(8):
            z = np.outer(r / s, c)
            th = np.sum(N * z * np.tanh(z), 1)
            s = np.sqrt(M2 / (1 + th / n))          # stationarity in sigma at fixed r
        z = np.outer(r / s, c)
        best = np.maximum(best, -n * np.log(s) - n * M2 / (2 * s * s) - n * r * r / 2 + np.sum(N * logcosh(z), 1))
    show(f"folded normal sigma at mu=0, n={n}", 2 * (best - L0))


def uniform_width(n=400, reps=600):
    """q-Gaussian sigma at the uniform law. Density proportional to ((x-L)(U-x))^m on (L, U), m >= 0.

    With sigma held the density is at most 1/(2 sigma), so the null supremum is the uniform log-likelihood.
    """
    off = np.concatenate([[0], np.geomspace(1e-3 / n, 2, 70)])
    D, W = [], []
    for _ in range(reps):
        x = rng.uniform(-1, 1, n)
        lo, hi = x.min() - off, x.max() + off
        with np.errstate(divide='ignore'):
            A, B = np.log(x - lo[:, None]).sum(1), np.log(hi[:, None] - x).sum(1)
        h = (hi[None] - lo[:, None]) / 2
        T = A[:, None] + B[None] - 2 * n * np.log(h)
        T[0], T[:, 0] = -1e9, -1e9                      # an observation at an endpoint allows m = 0 only
        f = lambda t: -n * np.log(h) + np.exp(t) * T - n * (gammaln(.5) + gammaln(np.exp(t) + 1) - gammaln(np.exp(t) + 1.5))
        best = max(golden(f, np.full(h.shape, -12.), np.full(h.shape, 5.)).max(), -n * np.log(2 * h[0, 0]))
        D.append(2 * (best + n * np.log(2)))
        W.append(-2 * n * np.log(h[0, 0]))
    show(f"q-Gaussian sigma at the uniform, n={n}", np.array(D))
    show("   lower bound 2n log(2 sigma / range)", np.array(W))


def beta_unequal(lam, reps=1000000):
    """p << q -> 0, n p / q = lam: the number of observations near 1 is Poisson."""
    J = rng.poisson(lam, reps)
    G = np.where(J > 0, rng.gamma(np.maximum(J, 1)), 0.)
    show(f"beta slower shape, n p/q={lam:g}", np.where(J > 0, 2 * (lam**.5 - G**.5)**2, 2 * (lam + rng.exponential(size=reps))))


def gev_bound(job, n=200, reps=225):
    """GEV at xi = -1: theta - x is Weibull(a, b) with a = -1/xi >= 1, mu = theta - b, sigma = b / a. Truth a = b = 1."""
    rng = np.random.default_rng([20270102, job])
    off = np.geomspace(1e-3 / n, 1, 120)
    D = []
    for _ in range(reps):
        y = rng.exponential(size=n)
        th = off - y.min()
        L = np.log(y + th[:, None])
        S = L.sum(1)
        def fit(logb):                                  # log b as a function of a, or profiled
            def f(a):
                aL = a[:, None] * L
                P = np.exp(aL).sum(1)
                lb = np.log(P / n) / a if logb is None else logb(a)
                return n * np.log(a) - n * a * lb + (a - 1) * S - P * np.exp(-a * lb)
            one = np.ones(len(off))
            return max(golden(f, one, 4 * one, 28).max(), f(one).max())
        full = fit(None)
        D.append([2 * (full - fit(lambda a: np.log(th + 1))), 2 * (full - fit(np.log))])
    return np.array(D)


HERE = Path(__file__).resolve().parent


# The cutoff each mechanism should give, from the chapters. Smaller is possible for a coefficient that the edge spares.
RULE = {'none': (3.84, 3.84), 'pivot': (3.84, 3.84), 'regular': (3.84, 3.84), 'flat': (3.84, 4.23), 'singular': (4.23, 5.14),
        'wall': (5.99, 5.99), 'two walls': (9.49, 10.4), 'vanishing index': (5.99, 7.38), 'rare counts': (5.99, 7.38), 'lost knee': (5.99, 7.1)}


def tally():
    """One verdict per family: its worst edge in faces.csv, and whether some edge is still open."""
    rows = list(csv.DictReader(open(HERE / 'faces.csv')))
    def level(c):
        c = c.split('..')[0].strip('<>=~')
        return -1 if c == '?' else 3 if c == 'inf' else 2 if float(c) > 4.5 else 1 if float(c) > 3.85 else 0
    fam = {}
    for r in rows:
        fam.setdefault(r['family'], []).append(r)
    listed = {r['family'] for r in csv.DictReader(open(HERE.parent / 'law-closure/slices.csv'))}
    listed |= {r['family'] for r in csv.DictReader(open(HERE.parent / 'existence-atlas/supplement.csv'))}
    assert listed == set(fam), listed ^ set(fam)
    for r in rows:
        assert r['basis'] in ('theorem', 'argument', 'simulated', 'expected', 'open'), r
        assert (r['basis'] == 'open') == (r['cutoff'] == '?'), r
        name, _, anchor = r['source'].partition('#')
        text = (HERE / name).read_text()
        slugs = {re.sub(r'[^\w\- ]', '', h.lower()).replace(' ', '-') for h in re.findall(r'^#+ (.*)$', text, re.M)}
        assert not anchor or anchor in slugs, r['source']
        if r['basis'] != 'open' and r['mechanism'] in RULE:
            lo, hi = RULE[r['mechanism']]
            c = [float(v) for v in re.findall(r'[\d.]*\d', r['cutoff'].replace('..', ' '))]
            assert lo <= min(c) and max(c) <= hi, r
    out, basis = {}, Counter()
    for f, rs in fam.items():
        best = max(level(r['cutoff']) for r in rs)
        out.setdefault((best, any(level(r['cutoff']) < 0 for r in rs)), []).append(f)
        basis[best, '/'.join(sorted({r['basis'] for r in rs if level(r['cutoff']) == best}))] += 1
    names = {3: 'no finite cutoff', 2: 'clearly above 3.84', 1: 'at most 4.5', 0: '3.84 or 3.85', -1: 'nothing known'}
    print(len(rows), 'edges,', len(fam), 'families')
    for k in sorted(out, reverse=True):
        print(f"{names[k[0]]:20s} {'+ open edges' if k[1] else '':12s} {len(out[k]):3d}  {' '.join(sorted(out[k]))}")
    print({(names[k], b): c for (k, b), c in sorted(basis.items(), reverse=True)})
    print('edges by basis', dict(Counter(r['basis'] for r in rows)))


JOBS = ([(folded_normal, ()), (inverse_gaussian, ())]
        + [(kumaraswamy, (m,)) for m in (.1, 1, 5)]
        + [(beta_second_shape, a) for a in ((.1, 1), (.5, 1), (2, 1), (5, 1), (3, .3), (.1, 100), (3, 100))]
        + [(uniform_width, ())] + [(beta_unequal, (v,)) for v in (.5, 2.5, 4)]
        + [(double_pareto, (w,)) for w in (0., 1, 4, 6, 8, 12, 20)])


def run(job):
    global rng
    rng = np.random.default_rng(20270102 + job)
    f, a = JOBS[job]
    f(*a)


if __name__ == '__main__':
    if sys.argv[1:] == ['gev']:
        with Pool(min(4, os.cpu_count())) as p:
            D = np.concatenate(p.map(gev_bound, range(4)))
        show("GEV mu at xi=-1, n=200", D[:, 0])
        show("GEV sigma at xi=-1, n=200", D[:, 1])
        sys.exit()
    tally()
    with Pool(min(4, os.cpu_count())) as p:
        p.map(run, range(len(JOBS)), chunksize=1)
