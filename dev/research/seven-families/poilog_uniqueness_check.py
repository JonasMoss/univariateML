#!/usr/bin/env python3
"""Checks for poilog-uniqueness.md. Fixed inputs, single thread, no output files.

  algebra   exact face derivatives in h = sdlog^2/2 (sympy)
  tie       rigorous (arb): sample 0 (ten times), 2 with meanlog held has two
            distinct global maximizers for some meanlog in (-0.11, -0.09)
  numerics  floating point only: linear programs behind the all-free conjecture

Run one part by naming it, or all parts with no argument.
"""
import os
import sys

os.environ.setdefault("OMP_NUM_THREADS", "1")

import numpy as np
import sympy as sp
from flint import acb, arb, ctx
from scipy.optimize import linprog


# ---------------------------------------------------------------- algebra
def algebra():
    """Coefficients of log p_k(h)/p_k(0) at h = 0, with u = k - lam."""
    u, lam, h, c, rho = sp.symbols("u lam h c rho")

    def d(f):  # derivative in meanlog
        return sp.expand(-lam * sp.diff(f, u) + lam * sp.diff(f, lam))

    q = [sp.Integer(1)]  # q[j] = (d/dmu)^j p / p
    for _ in range(6):
        q.append(sp.expand(d(q[-1]) + u * q[-1]))
    s_h, s_hh = q[2], sp.expand(q[4] - q[2] ** 2)
    s_hm, s_mm = sp.expand(q[3] - q[1] * q[2]), sp.expand(q[2] - q[1] ** 2)
    assert s_h == u**2 - lam
    assert sp.expand(s_hh + 4 * lam * u**2 + 4 * lam * u - 2 * lam**2 + lam) == 0
    assert sp.expand(s_hm + 2 * lam * u + lam) == 0 and s_mm == -lam
    # free meanlog, mean(u) = 0 and mean(u^2) = lam: profile second derivative
    face = {u**2: lam, u: 0}
    val = s_hh.subs(u**2, lam).subs(u, 0) - s_hm.subs(u, 0) ** 2 / s_mm
    assert sp.expand(val + 2 * lam**2) == 0
    # the pointwise version: constant in u after adding multiples of the scores
    lhs = s_hh + 2 * c * s_hm + c**2 * s_mm + 4 * lam * s_h + 4 * lam * (1 + c) * u
    assert sp.expand(lhs + 2 * lam**2 + lam * (1 + c) ** 2) == 0
    # (e^{c mu} p^2 D)'' / (e^{c mu} p^2) with D = -(log p)'' and A = (log p)'
    m = sp.symbols("m")
    p = sp.Function("p")(m)
    a = sp.diff(p, m) / p
    dd = -sp.diff(a, m)
    left = sp.diff(sp.exp(c * m) * p**2 * dd, m, 2) / (sp.exp(c * m) * p**2)
    lp = lambda f: sp.diff(f, m, 2) + 2 * a * sp.diff(f, m)  # noqa: E731
    sh = sp.diff(p, m, 2) / p
    hess = lp(sh) + 2 * c * sp.diff(sh, m) + c**2 * sp.diff(a, m)
    assert sp.simplify(sp.expand(left + hess)) == 0
    print("algebra: face derivatives and the Wronskian identity hold exactly")


# -------------------------------------------------------------------- tie
Z = 9  # truncation of the standard normal integral
N0, K = 10, 2  # ten zeros and one two


def sup_abs(coef, k):
    """Upper bound over y > 0 of |poly(y)| y^k e^-y / k!, poly given by coef."""
    best = arb(0)
    step = arb(1) / 256
    top = 0.0
    for i in range(256 * 40):  # y in [0, 40]
        y = step * i + step * arb(0.5, 0.5)
        v = arb(0)
        for a in reversed(coef):
            v = v * y + a
        top = max(top, float((abs(v) * y**k * (-y).exp()).upper()))
    # beyond 40 each monomial y^j e^-y with j <= 6 decreases
    y = arb(40)
    tail = sum((abs(arb(a)) * y ** (j + k) * (-y).exp() for j, a in enumerate(coef)), arb(0))
    best = arb(max(top, float(tail.upper())) * (1 + 1e-12))
    return best / arb(k).gamma() / k if k else best


def deriv_polys(k, n):
    """(d/dt)^n of e^{kt-y}/k!, y = e^t, equals poly(y) times it."""
    out, p = [[1]], [1]
    for _ in range(n):
        q = [0] * (len(p) + 1)
        for j, a in enumerate(p):
            q[j] += a * (j + k)
            q[j + 1] -= a
        p = q
        out.append(p)
    return out


def mass(mu, s, k):
    """Arb enclosure of p_k(mu, s)."""
    mu, s = arb(mu), arb(s)

    def f(z, _):
        t = acb(mu) + s * z
        return (k * t - t.exp() - z * z / 2).exp()

    v = acb.integral(f, -Z, Z).real / (2 * arb.pi()).sqrt()
    v = v / (arb(k) + 1).gamma()
    # f_k <= 1 and P(|N| > Z) <= exp(-Z^2/2)
    t = (-arb(Z * Z) / 2).exp()
    return v + t * arb(0.5, 0.5)


def poisson(mu, k):
    mu = arb(mu)
    return (k * mu - mu.exp()).exp() / (arb(k) + 1).gamma()


def ball(center, radius):
    return center + arb(0, 1) * radius


def tie():
    ctx.prec = 80
    lo, hi, hs = arb("-0.11"), arb("-0.09"), arb("0.5")
    b = {}
    for k in (0, K):
        ps = deriv_polys(k, 4)
        b[k] = [sup_abs(ps[j], k) for j in range(5)]  # sup |f_k^{(j)}|
    # total variation of f_k is 2 sup f_k for k > 0 and 1 for k = 0;
    # |p_h| = |int f' G_h'| <= TV(f) sup|G_h'|, sup|G_h'| = e^{-1/2}/(2h sqrt(2 pi))
    g = (-arb(1) / 2).exp() / (2 * (2 * arb.pi()).sqrt())
    tv = {0: arb(1), K: 2 * b[K][0]}

    def lip_h(k, h):  # Lipschitz constant in half-variance above h
        return b[k][2] if not h > 0 else min(b[k][2], tv[k] * g / h, key=float)

    def loglik(p0, pk):
        return N0 * p0.log() + pk.log()

    zero = lambda m: loglik(poisson(m, 0), poisson(m, K))  # noqa: E731
    calls = 0

    def encl(m, h, rm, rh):
        """Enclosure of the log likelihood on a box in (meanlog, half-variance)."""
        nonlocal calls
        calls += 1
        out = []
        for k in (0, K):
            r = b[k][1] * rm + lip_h(k, h - rh) * rh
            v = ball(mass(m, (2 * h).sqrt(), k), r)
            if not v > 0:
                return None
            out.append(v)
        return loglik(*out)

    # Step 1: sigma = 0 beats every 0 < h <= 1/2, for each meanlog in [lo, hi].
    # On 0 < h <= d use log(1+x) <= x and a second-order Taylor bound.
    d = arb(1) / 64
    for i in range(40):
        m = lo + (hi - lo) * (arb(i) + arb(0.5, 0.5)) / 40
        lam = m.exp()
        slope = N0 * (lam**2 - lam) + (K - lam) ** 2 - lam
        curv = N0 * b[0][4] / poisson(m, 0) + b[K][4] / poisson(m, K)
        assert slope + curv * d / 2 < 0
    stack = [(lo, hi, d, hs)]
    while stack:
        m0, m1, h0, h1 = stack.pop()
        m, h, rm, rh = (m0 + m1) / 2, (h0 + h1) / 2, (m1 - m0) / 2, (h1 - h0) / 2
        v = encl(m, h, rm, rh)
        if v is not None and v < zero(ball(m, rm)):
            continue
        assert calls < 60000
        if float(rm) * 1.0 > float(rh):
            stack += [(m0, m, h0, h1), (m, m1, h0, h1)]
        else:
            stack += [(m0, m1, h0, h), (m0, m1, h, h1)]
    print("tie: Poisson beats 0 < sdlog <= 1 on the whole meanlog interval;", calls, "boxes")

    # Step 2: at lo the Poisson beats every h >= 1/2.
    # p_0 <= max(e^-lam, 1/2) = 1/2 and p_2 <= 1/(2 sigma sqrt(2 pi)).
    lam = lo.exp()
    assert (-lam).exp() < arb(1) / 2
    top = arb(12)
    bound = N0 * (arb(1) / 2).log() - (2 * top * (2 * arb.pi()).sqrt()).log()
    assert bound < zero(lo)
    calls = 0
    stack = [(hs, top**2 / 2)]
    while stack:
        h0, h1 = stack.pop()
        h, rh = (h0 + h1) / 2, (h1 - h0) / 2
        v = encl(lo, h, arb(0), rh)
        if v is not None and v < zero(lo):
            continue
        assert calls < 60000
        stack += [(h0, h), (h, h1)]
    print("tie: at meanlog -0.11 the Poisson is the only global fit;", calls, "intervals")

    # Step 3: at hi some sigma > 1 beats the Poisson.
    big = loglik(mass(hi, 3, 0), mass(hi, 3, K))
    assert big > zero(hi)
    print("tie: at meanlog -0.09, sdlog 3 beats the Poisson by", (big - zero(hi)).str(5))
    print("tie: PROVED, two global fits at some meanlog in (-0.11, -0.09)")


# --------------------------------------------------------------- numerics
def curve(lam, s, k):
    """A, D, D', D'' at counts k, by the trapezoid rule on the posterior."""
    v, mu, out = 1 / s**2, np.log(lam), []
    for th in k + v * mu:
        t = min(th / v, np.log(max(th, 1))) if th > 0 else th / v
        for _ in range(300):
            t += np.clip((th - np.exp(t) - v * t) / (v + np.exp(t)), -3, 3)
        e = np.exp(t)
        sd = 1 / np.sqrt(v + e)
        left, right = min(9.5 * s, 45 / e + 1), min(9.5 * sd, np.log1p(45 / e) + 1)
        y = np.concatenate(
            [-np.sinh(np.linspace(np.arcsinh(left / sd), 0, 1501)) * sd,
             np.sinh(np.linspace(0, np.arcsinh(right / sd), 1501))[1:] * sd])
        w = np.exp(-e * (np.expm1(y) - y) - v * y * y / 2) * np.gradient(y)
        w /= w.sum()
        ey = np.exp(y)
        c = y - w @ y
        c2, c3, c4 = w @ c**2, w @ c**3, w @ c**4
        out.append((e * (w @ ey), v * e * (w @ (c * ey)), -(v**3) * c3, -(v**4) * (c4 - 3 * c2**2)))
    r, d, d1, d2 = np.array(out).T
    return k - r, d, d1, d2


def grid(lam, s):
    g = [np.arange(0, 31)]
    if lam > 10:
        g.append(np.round(lam + np.sqrt(lam + (lam * s) ** 2) * np.linspace(-8, 8, 41)))
    top = min(1e10, max(100, 3 * lam * np.exp(6 * s)))
    g.append(np.round(np.logspace(1.5, np.log10(top), 40)))
    g = np.unique(np.concatenate(g))
    return g[g >= 0]


def numerics():
    """Smallest normalized curvature over nonnegative weights at a critical point."""
    cs = np.concatenate([-np.logspace(-2, 3, 61), np.linspace(-2, 1, 31), np.logspace(-1, 2, 13)])
    low = np.inf
    for s in (0.3, 0.7, 1.0, 1.5, 2.5, 5.0):
        for lam in (1e-2, 1e-1, 1.0, 10.0, 1e3):
            a, d, d1, d2 = curve(lam, s, grid(lam, s))
            for c in cs:
                y = 2 * a + c
                f = d * y * y + 2 * d1 * y + d2 - 2 * d * d
                size = d * y * y + 2 * abs(d1 * y) + abs(d2) + 2 * d * d
                e1, e2 = a / size, (a * a - d) / size
                eq = np.array([e1 / abs(e1).max(), e2 / abs(e2).max(), np.ones(len(a))])
                r = linprog(f / size, A_eq=eq, b_eq=[0, 0, 1], method="highs")
                if r.status == 0:
                    low = min(low, r.fun)
    print("numerics (not a proof): smallest normalized curvature %.4g > 0" % low)
    assert low > 0


if __name__ == "__main__":
    parts = {"algebra": algebra, "tie": tie, "numerics": numerics}
    for name in sys.argv[1:] or parts:
        parts[name]()
