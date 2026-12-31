"""Reference answers: exact existence criteria plus high-precision maximisers.

Canonical coefficients: gamma, weibull, lomax (shape, scale); lnorm (mu, sigma);
logis, cauchy (location, scale); t (df, location, scale); beta (a, b);
nbinom (size, mu).
"""
from collections import Counter
from fractions import Fraction

import mpmath as mp
import numpy as np

from settings import DPS

mp.mp.dps = DPS
INF = mp.inf


def loglik(family, par, x):
    """High-precision log likelihood; NaN outside the parameter space."""
    try:
        p = [mp.mpf(v) for v in par]
    except (TypeError, ValueError):
        return mp.nan
    if not all(mp.isfinite(v) for v in p):
        return mp.nan
    x = [mp.mpf(float(v)) for v in x]
    n = len(x)
    log, lg = mp.log, mp.loggamma
    positive = {"lnorm": p[1:], "logis": p[1:], "cauchy": p[1:], "t": [p[0], p[-1]]}.get(family, p)
    if min(positive) <= 0:
        return mp.nan
    if family == "gamma":
        k, s = p
        return sum((k - 1) * log(v) - v / s for v in x) - n * (lg(k) + k * log(s))
    if family == "weibull":
        k, s = p
        return sum(log(k / s) + (k - 1) * log(v / s) - (v / s) ** k for v in x)
    if family == "lnorm":
        m, s = p
        return sum(-log(v) - (log(v) - m) ** 2 / (2 * s * s) for v in x) - n * (log(s) + log(2 * mp.pi) / 2)
    if family == "logis":
        m, s = p
        return sum(-abs(v - m) / s - 2 * mp.log1p(mp.exp(-abs(v - m) / s)) for v in x) - n * log(s)
    if family == "cauchy":
        m, s = p
        return sum(-mp.log1p(((v - m) / s) ** 2) for v in x) - n * log(mp.pi * s)
    if family == "t":
        d, m, s = p
        c = lg((d + 1) / 2) - lg(d / 2) - log(d * mp.pi) / 2 - log(s)
        return n * c - (d + 1) / 2 * sum(mp.log1p(((v - m) / s) ** 2 / d) for v in x)
    if family == "beta":
        a, b = p
        return sum((a - 1) * log(v) + (b - 1) * mp.log1p(-v) for v in x) - n * (lg(a) + lg(b) - lg(a + b))
    if family == "nbinom":
        r, m = p
        tot = mp.mpf(0)
        for v, c in Counter(x).items():
            tot += c * (sum(log(r + j) for j in range(int(v))) - lg(v + 1) + v * log(m / (r + m))
                        - r * mp.log1p(m / r))
        return tot
    if family == "lomax":
        k, s = p
        return n * log(k / s) - (k + 1) * sum(mp.log1p(v / s) for v in x)
    raise ValueError(family)


def root_log(f, start):
    """Root of an increasing function of a positive argument, solved in its logarithm."""
    g = lambda t: f(mp.exp(t))
    lo = hi = mp.log(start)
    while g(lo) > 0:
        lo -= 1
    while g(hi) < 0:
        hi += 1
    if lo == hi:
        return mp.exp(lo)
    return mp.exp(mp.findroot(g, (lo, hi), solver="anderson", tol=mp.mpf(10) ** (-2 * DPS + 24), maxsteps=400))


def newton_concave(value, grad_hess, start):
    p = [mp.mpf(v) for v in start]
    cur = value(p)
    for _ in range(300):
        g, (haa, hab, hbb) = grad_hess(p)
        det = haa * hbb - hab * hab
        step = [-(hbb * g[0] - hab * g[1]) / det, -(haa * g[1] - hab * g[0]) / det]
        gain, t = step[0] * g[0] + step[1] * g[1], mp.mpf(1)
        while True:
            q = [p[0] + t * step[0], p[1] + t * step[1]]
            new = value(q)
            if new >= cur - mp.mpf(10) ** (8 - DPS) * (1 + abs(cur)):
                break
            t /= 2
        p, cur = q, new
        if abs(gain) < mp.mpf(10) ** (-DPS + 20):
            return p
    raise RuntimeError("Newton iteration did not converge")


def fixed_df(x, taus, iters=3000):
    """ECM (parameter-expanded) for location-scale t at each tau = 1/df, vectorised."""
    nu = 1 / taus[:, None]
    m = np.full((len(taus), 1), np.median(x))
    s2 = np.full((len(taus), 1), np.mean((x - np.median(x)) ** 2))
    for _ in range(iters):
        w = (nu + 1) / (nu + (x - m) ** 2 / s2)
        m2 = (w * x).sum(1, keepdims=True) / w.sum(1, keepdims=True)
        t2 = (w * (x - m2) ** 2).sum(1, keepdims=True) / w.sum(1, keepdims=True)
        done = np.max(np.abs(t2 / s2 - 1)) < 1e-13
        m, s2 = m2, t2
        if done:
            break
    return m[:, 0], np.sqrt(s2[:, 0])


def polish_t(x, df, m, s):
    """Newton on the score, with df free (df=None fixed at one)."""
    x = [mp.mpf(float(v)) for v in x]
    n = len(x)

    def score(tau, a, ls):
        d, s = 1 / tau, mp.exp(ls)
        z = [(v - a) / s for v in x]
        w = [(d + 1) / (d + v * v) for v in z]
        gm = sum(p * q for p, q in zip(w, z))
        gs = sum(p * q * q for p, q in zip(w, z)) - n
        gd = n * (mp.digamma((d + 1) / 2) - mp.digamma(d / 2)) - sum(mp.log1p(v * v / d) for v in z) \
            + sum(p * v * v / d for p, v in zip(w, z)) - mp.mpf(n) / d
        return gd * d * d, gm, gs
    kw = dict(tol=mp.mpf(10) ** (-DPS), maxsteps=60)
    if df is None:
        r = mp.findroot(lambda a, ls: score(mp.mpf(1), a, ls)[1:], (m, mp.log(s)), **kw)
        return mp.mpf(1), r[0], mp.exp(r[1])
    r = mp.findroot(score, (mp.mpf(1) / df, m, mp.log(s)), **kw)
    return 1 / r[0], r[1], mp.exp(r[2])


def truth(family, x):
    """dict(exists, sup, modes, limit): modes lists every local maximiser found, best first."""
    out = dict(exists=False, sup=INF, modes=[], limit="unbounded", limit_sup=None)
    X = [mp.mpf(float(v)) for v in x]
    n = len(X)
    xbar = sum(X) / n
    constant = min(x) == max(x)
    mult = max(Counter(X).values())

    def attained(*pars):
        modes = sorted(((loglik(family, p, x), tuple(p)) for p in pars), key=lambda q: -q[0])
        out.update(exists=True, sup=modes[0][0], modes=modes, limit="")
        return out

    if family == "nbinom":
        xi = [int(v) for v in x]
        mean = Fraction(sum(xi), n)
        var = Fraction(sum(v * v for v in xi), n) - mean**2
        if var <= mean:
            out.update(limit="Poisson", sup=sum(v * mp.log(xbar) - xbar - mp.loggamma(v + 1) for v in X))
            return out
        cnt = Counter(xi)
        score = lambda r: n * mp.log1p(xbar / r) - sum(c * sum(1 / (r + j) for j in range(v)) for v, c in cnt.items())
        # The score is positive at the origin side and has one sign change.
        return attained((root_log(lambda r: score(r), float(mean**2 / (var - mean))), xbar))
    if family == "lomax":
        exp_sup = -n * (mp.log(xbar) + 1)
        y = np.array([float(v / xbar) for v in X])
        q = np.logspace(-4, 9, 5000)
        A = np.array([np.log1p(t * y).mean() for t in q])
        B = np.array([(y / (1 + t * y)).mean() for t in q])
        D = 1 - q * B / A - q * B  # q times the derivative of the profile
        Y = [v / xbar for v in X]
        AA = lambda t: sum(mp.log1p(t * v) for v in Y) / n
        BB = lambda t: sum(v / (1 + t * v) for v in Y) / n
        dd = lambda t: (lambda e: 1 - e * BB(e) / AA(e) - e * BB(e))(mp.exp(t))
        pars = []
        if D[0] > 0:
            assert sum(v * v for v in X) / n > 2 * xbar**2
        else:
            assert sum(v * v for v in X) / n <= 2 * xbar**2, "peak below the search grid"
        for i in np.nonzero((D[:-1] > 0) & (D[1:] <= 0))[0]:
            t = mp.exp(mp.findroot(dd, (mp.log(q[i]), mp.log(q[i + 1])), solver="anderson",
                                   tol=mp.mpf(10) ** (-DPS)))
            pars.append((1 / AA(t), xbar / t))
        if pars:
            attained(*pars)
        out["limit_sup"] = exp_sup
        if not pars or out["sup"] < exp_sup:
            out.update(exists=False, sup=exp_sup, limit="exponential")
        return out
    if constant:
        return out
    if family == "lnorm":
        lx = [mp.log(v) for v in X]
        m = sum(lx) / n
        return attained((m, mp.sqrt(sum((v - m) ** 2 for v in lx) / n)))
    if family == "gamma":
        s = mp.log(xbar) - sum(mp.log(v) for v in X) / n
        k = root_log(lambda k: s - (mp.log(k) - mp.digamma(k)), 1 / (2 * s))
        return attained((k, xbar / k))
    if family == "weibull":
        lx = [mp.log(v) for v in X]
        m = sum(lx) / n
        c = [v - m for v in lx]

        def g(k):
            e = [mp.exp(k * v) for v in c]
            return sum(a * b for a, b in zip(e, c)) / sum(e) - 1 / k
        k = root_log(g, 1 / mp.sqrt(sum(v * v for v in c) / n))
        return attained((k, mp.exp(m) * (sum(mp.exp(k * v) for v in c) / n) ** (1 / k)))
    if family == "beta":
        g1, g2 = sum(mp.log(v) for v in X) / n, sum(mp.log1p(-v) for v in X) / n
        val = lambda p: -INF if min(p) <= 0 else \
            p[0] * g1 + p[1] * g2 + mp.loggamma(p[0] + p[1]) - mp.loggamma(p[0]) - mp.loggamma(p[1])

        def gh(p):
            a, b = p
            t0, t1 = mp.digamma(a + b), mp.psi(1, a + b)
            return (g1 + t0 - mp.digamma(a), g2 + t0 - mp.digamma(b)), (t1 - mp.psi(1, a), t1, t1 - mp.psi(1, b))
        aux = xbar * (1 - xbar) / (sum((v - xbar) ** 2 for v in X) / n) - 1
        return attained(newton_concave(val, gh, (xbar * aux, (1 - xbar) * aux)))
    if family == "logis":
        c = [v - xbar for v in X]
        sd = mp.sqrt(sum(v * v for v in c) / n)
        c = [v / sd for v in c]

        def val(p):
            a, b = p
            if a <= 0:
                return -INF
            return n * mp.log(a) + sum(-(a * v - b) - 2 * mp.log1p(mp.exp(-(a * v - b))) for v in c)

        def gh(p):
            a, b = p
            u = [1 / (1 + mp.exp(a * v - b)) for v in c]
            h = [2 * t * (1 - t) for t in u]
            return ((n / a + sum((2 * t - 1) * v for t, v in zip(u, c)), sum(1 - 2 * t for t in u)),
                    (-n / a**2 - sum(t * v * v for t, v in zip(h, c)), sum(t * v for t, v in zip(h, c)), -sum(h)))
        a, b = newton_concave(val, gh, (mp.mpf("1.8"), mp.mpf(0)))
        return attained((xbar + sd * b / a, sd / a))
    centre, spread = float(np.median(x)), float(np.std(x))
    z = (np.asarray(x) - centre) / spread
    back = lambda p: (*p[:-2], mp.mpf(centre) + mp.mpf(spread) * p[-2], mp.mpf(spread) * p[-1])
    Z = [(v - mp.mpf(centre)) / mp.mpf(spread) for v in X]
    if family == "cauchy":
        values = Counter(X)
        if 2 * mult > n:
            return out
        if 2 * mult == n:
            if len(values) == 2:
                a, b = sorted(values)
                return attained(((a + b) / 2, (b - a) / 2))  # one point of the maximising semicircle
            atom = [v for v, c in values.items() if 2 * c == n][0]
            out.update(limit="collapse at the atom, finite supremum",
                       sup=-n * mp.log(mp.pi) - 2 * sum(mp.log(abs(v - atom)) for v in X if v != atom))
            return out
        m, s = fixed_df(z, np.array([1.0]), 200000)
        return attained(back(polish_t(Z, None, m[0], s[0]))[1:])
    if family == "t":  # df restricted to [1, infinity)
        if 2 * mult > n:
            return out
        assert 2 * mult < n
        tau = np.r_[np.logspace(-5, -2, 40)[:-1], np.linspace(0.01, 1, 200)]
        m, s = fixed_df(z, tau)
        from scipy.special import gammaln
        nu = 1 / tau
        prof = n * (gammaln((nu + 1) / 2) - gammaln(nu / 2) - np.log(nu * np.pi) / 2 - np.log(s)) - \
            (nu + 1) / 2 * np.log1p(((z - m[:, None]) / s[:, None]) ** 2 / nu[:, None]).sum(1)
        var = sum((v - xbar) ** 2 for v in X) / n
        kurt = sum((v - xbar) ** 4 for v in X) / n / var**2 - 3
        normal = -n * (mp.log(2 * mp.pi * var) + 1) / 2
        pars = []
        for i in range(1, len(tau) - 1):
            if prof[i] >= prof[i - 1] and prof[i] > prof[i + 1] and tau[i] > 1e-4:
                pars.append(back(polish_t(Z, nu[i], m[i], s[i])))
        if prof[-1] > prof[-2]:
            pars.append(back(polish_t(Z, None, m[-1], s[-1])))
        if pars:
            attained(*pars)
        assert pars or kurt <= 0, "peak below the search grid"
        out["limit_sup"] = normal
        if not pars or out["sup"] < normal:
            out.update(exists=False, sup=normal, limit="normal")
        return out
    raise ValueError(family)


def witness(family, x):
    """Likelihood on an escaping path when SciPy also frees loc (and scale for beta)."""
    delta = mp.mpf(10) ** -100000
    X = [mp.mpf(float(v)) for v in x]
    n, lo, hi = len(X), min(X), max(X)
    y = [v - lo + delta for v in X]
    ly = [mp.log(v) for v in y]
    m = sum(1 for v in X if v == lo)
    if family == "lnorm":
        mu = sum(ly) / n
        var = sum((v - mu) ** 2 for v in ly) / n
        if var == 0:
            return INF
        return -sum(ly) - n * (mp.log(2 * mp.pi * var) + 1) / 2
    if m == n:
        return INF
    if family == "beta":
        width = hi - lo + 2 * delta
        return sum(-mp.log(v / width) / 2 - mp.log((hi + delta - w) / width) / 2 for v, w in zip(y, X)) \
            - n * mp.log(mp.pi * width)
    mean = sum(y) / n
    if family == "gamma":
        return sum(-v / 2 - w / (2 * mean) for v, w in zip(ly, y)) - n * mp.log(mp.pi * 2 * mean) / 2
    if family == "weibull":
        return sum(mp.log(mp.mpf(1) / (2 * mean)) - (v - mp.log(mean)) / 2 - mp.sqrt(w / mean) for v, w in zip(ly, y))
    if family == "lomax":  # scale tends to zero with loc = min(x)
        k = mp.mpf(m) / (2 * (n - m))
        return n * mp.log(k / delta) - (k + 1) * sum(mp.log1p((v - lo) / delta) for v in X)
