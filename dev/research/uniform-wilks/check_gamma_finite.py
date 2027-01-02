"""Checks for gamma-finite.md. The part called `lemma` is used in the proof; the rest is independent evidence.

python3 check_gamma_finite.py          everything, pool of 4
python3 check_gamma_finite.py lemma    only the inequalities used in the proof
"""
import sys
from fractions import Fraction as Q
from math import comb
from multiprocessing import Pool

import numpy as np
from scipy.special import digamma, gammainc, gammaincc, gammaln, loggamma, polygamma

# ---------- special functions, with series where the direct formula cancels ----------


def k(a):
    a = np.asarray(a, float)
    b = np.maximum(a, 50.0)
    return np.where(a < 50, np.log(a) - digamma(a), 1/(2*b) + 1/(12*b**2) - 1/(120*b**4) + 1/(252*b**6))


def N(a):
    a = np.asarray(a, float)
    b, c = np.maximum(a, 50.0), np.minimum(a, 50.0)
    big = np.log(b)/2 - np.log(2*np.pi)/2 - .5 - 1/(6*b) + 1/(90*b**3) - 1/(210*b**5)
    return np.where(a < 50, c*digamma(c) - c - gammaln(c), big)


m = lambda a: a*a*polygamma(1, a) - a
mu = lambda a: -(2*a*a*polygamma(1, a) + a**3*polygamma(2, a) - a)  # -a m'(a)


def q(t):
    u = np.maximum(t, .05)
    return np.where(t < .05, .5 + t/12 - t**3/720 + t**5/30240, -1/np.expm1(-u) - 1/u)


# ---------- the inequalities of the proof ----------


def theta(n):
    """Upper bound for sup_y {1 - e^y (1-y/c)_+^c} / y^2 with c = (n-1)/2."""
    c = (n - 1)/2
    t = np.concatenate([np.linspace(0, 1, 200001)[1:-1], [1.0]])
    with np.errstate(divide="ignore"):
        Y = -c*(np.log1p(-t) + t)
    num = -np.expm1(-Y)  # increasing in t
    t0 = .001
    small = (-(np.log1p(-t0) + t0))/t0**2/c  # Y/y^2 increases in t
    i = np.searchsorted(t, t0)
    return max(small, np.max(num[i:]/(c*t[i-1:-1])**2))


def small_shape(n, top):
    """Largest a_L <= top such that (L) holds for all a <= a_L."""
    T = theta(n)
    a0 = np.exp(-np.euler_gamma - 2*T - 1/(n - 1))/n*.99  # below this (L) is proved by hand
    a = np.exp(np.linspace(np.log(a0), np.log(top), int(np.log(top/a0)/4e-4) + 2))
    r, lo, hi, s = a[1]/a[0], a[:-1], a[1:], n/(n - 1)
    left = n*T*mu(lo)*r*r*m(lo)
    right = s*hi*k(s*hi)*(m(s*hi) - n*lo*k(n*lo))
    bad = np.flatnonzero(left > right*(1 - 1e-9))
    return a[bad[0]] if len(bad) else a[-1]


def large_shape_box(lo=.5, hi=1/1.3, vmax=1/60, s=.14):
    """Minimum over boxes of the slack in (S), p = 1/a in [lo, hi], v = 1/n in [0, vmax]."""
    p = np.linspace(lo, hi, 6001)
    p0, p1 = p[:-1], p[1:]
    kh = lambda x: k(1/x)
    worst = np.inf
    vs = np.linspace(0, vmax, 401)
    for v0, v1 in zip(vs[:-1], vs[1:]):
        sig = (1 - v1**2)/(3*(1 + 3*v1))
        w = kh(p0) - kh(v1*p0)  # k(p) - k(vp) increases in p, decreases in v
        La = (1 - v0)*p1**2/(6*(1 + sig*p0/(1 + s*p0))*w)
        pt = p0*(1 - v1)
        worst = min(worst, np.min((1 - La)/(1 - v0*La)*m(1/pt) - .5 - v1*p1/12))
    return worst


def knee_slack(s=.14):
    """Slack in m(a) - 1/2 >= {1 + s/(n^2 a)}/{6(a+s)} for n >= 60: a in [1.3, 2] on boxes."""
    a = np.linspace(1.3, 2, 20001)
    return np.min(m(a[1:]) - .5 - (1 + s/3600/a[:-1])/(6*(a[:-1] + s)))


def mul(A, B):
    C = {}
    for (i, j), x in A.items():
        for (l, r), y in B.items():
            C[i+l, j+r] = C.get((i+l, j+r), 0) + x*y
    return C


def add(*terms):
    C = {}
    for c, A in terms:
        for e, x in A.items():
            C[e] = C.get(e, 0) + Q(c)*x
    return C


def bernstein_min(A, P, V):
    """Smallest Bernstein coefficient of a polynomial on [0,P]x[0,V]; exact."""
    M, L = max(i for i, _ in A), max(j for _, j in A)
    A = {(i, j): x*P**i*V**j for (i, j), x in A.items()}
    return min(sum(A.get((i, j), 0)*Q(comb(I, i), comb(M, i))*Q(comb(J, j), comb(L, j))
                   for i in range(I+1) for j in range(J+1)) for I in range(M+1) for J in range(L+1))


def large_shape_polynomial(s=Q(14, 100)):
    """(S) for p <= 1/2, v <= 1/60: exact rational arithmetic. Returns two minima that must be positive."""
    one, p, v = {(0, 0): Q(1)}, {(1, 0): Q(1)}, {(0, 1): Q(1)}
    S1 = add((1, one), (s, p))
    B = mul(add((3, one), (9, v)), S1)                     # 1 + sigma-hat = A/B
    A = add((1, B), (1, p), (-1, mul(p, mul(v, v))))
    Om = add((3, one), (Q(1, 2), p), (Q(1, 2), mul(p, v)), (Q(-3, 59), mul(p, mul(p, p))))
    AO = mul(A, Om)
    D = add((1, AO), (-1, mul(mul(v, p), B)))
    U = add((1, mul(p, AO)), (-1, mul(mul(v, p), AO)))      # p-tilde = U/D
    D2, U2 = mul(D, D), mul(U, U)
    p2, v2 = mul(p, p), mul(v, v)
    left = add((Q(1, 2), p), (Q(1, 12), p2), (Q(-1, 120), mul(p2, p2)), (Q(-1, 2), mul(v, p)), (Q(-1, 12), mul(v2, p2)))
    F = add((1, mul(left, mul(D2, D2))), (Q(-1, 2), mul(U, mul(D, D2))), (Q(-1, 12), mul(U2, D2)), (Q(1, 120), mul(U2, U2)))
    F = {e: x for e, x in F.items() if x}
    assert all(i >= 3 and j >= 1 for i, j in F)             # divisible by v p^3
    G = {(i-3, j-1): x for (i, j), x in F.items()}
    return float(bernstein_min(G, Q(1, 2), Q(1, 60))), float(bernstein_min(D, Q(1, 2), Q(1, 60)))


def middle(n):
    """Lemma 1 between the small-w bound and (L), for one n. Returns (w_n, a_L, W, points, smallest slack)."""
    wn = 2/(9*(n + 3))/(1/27 + n**4/(15*(n*n - 1)*(n + 3)*(n + 5)))
    aL = small_shape(n, 1.3)
    w_of = lambda a: k(a) - k(n*a)
    lo, hi = 1e-3, 1e4
    for _ in range(200):
        mid = np.sqrt(lo*hi)
        lo, hi = (mid, hi) if w_of(mid) > wn*.999 else (lo, mid)
    amax = hi
    step = lambda w: np.minimum(np.minimum(.1*w*w, .02), .3/w)/(n - 1)  # in log a
    J = 60
    E_goal = 20*np.linspace(0, 1, J + 1)**3
    span = E_goal[-1]/((n - 1)/2) + .1
    d = min(step(wn)/2, 1e-4, step(w_of(aL))/2)
    size = int((np.log(amax/aL) + span)/d) + 3
    la = np.log(aL) + d*np.arange(size)
    a = np.exp(la)
    W, phi = w_of(a), N(n*a) - n*N(a)
    idx, i, last = [0], 0, int(np.log(amax/aL)/d) + 1
    while i < last:
        i += max(1, int(step(W[i])/d))
        idx.append(i)
    idx = np.array(idx)
    # nodes: offsets with roughly equal steps in E = -log P, chosen per block
    H = np.empty(len(idx))
    b = 0
    while b < len(idx):
        I = idx[b:b+4000]
        I = I[la[I] - la[I[0]] < .05]
        i0 = I[0]
        off = np.unique(np.searchsorted(-(phi[i0:] - phi[i0]), E_goal))
        off = off[off + I[-1] < size]
        K = I[:, None] + off[None]
        x = W[I][:, None] - W[K]
        f = n*q(n*x) - q(x)
        e = phi[I][:, None] - phi[K]
        ee = np.exp(-e)
        H[b:b+len(I)] = f[:, 0] + np.sum(np.diff(f, axis=1)*(ee[:, :-1] - ee[:, 1:])/np.diff(e, axis=1), axis=1)
        b += len(I)
    # h(w) >= H/w at the grid points; h and alpha decrease, so compare neighbours
    wg = W[idx]                                             # decreasing
    slack = 1 - k(H[:-1]/wg[:-1]/(n - 1))/wg[1:]
    assert wg[-1] < wn
    return n, wn, aL, wg[0], len(idx), slack.min()


# ---------- independent evidence: exact tails by quadrature ----------


def kappa(w, n, M=24):
    """log of the density factor kappa_n(w) up to a constant, by Talbot inversion of its Laplace transform."""
    w = w[:, None]
    r = 2*M/5/w
    th = (np.arange(1, M)*np.pi/M)[None]
    cot = 1/np.tan(th)
    s = np.concatenate([r + 0j, r*th*(cot + 1j)], 1)
    wt = np.concatenate([np.full_like(r, .5) + 0j, np.broadcast_to(1 + 1j*(th + (th*cot - 1)*cot), (len(w), M-1))], 1)
    lg = s*w + n*loggamma(s/n) - loggamma(s) + s*np.log(n)
    c = lg.real.max(1, keepdims=True)
    return np.log((np.exp(lg - c)*wt).real.sum(1)*r[:, 0]/M) + c[:, 0]


def bisect(f, lo, hi):
    for _ in range(60):
        mid = (lo + hi)/2
        up = f(mid) > 0
        lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
    return (lo + hi)/2


def exact(n, a, cs):
    """P(D > c) for mean and scale at shape a."""
    lam = n*a
    x, g = np.polynomial.legendre.leggauss(160)
    l0, l1 = -14 + np.log(k(a)), np.log(k(a)*n + 60/min(lam, 30*a*n))
    lw = (x + 1)/2*(l1 - l0) + l0
    w = np.exp(lw)
    d = kappa(w, n) - lam*w + lw
    d = np.exp(d - d.max())*g
    d /= d.sum()
    hat = np.exp(bisect(lambda y: k(np.exp(y)) - w, np.full_like(w, -40.), np.full_like(w, 45.)))
    out = []
    for c in cs:
        # mean: N(hat) - N(a1) = c/2n
        a1 = np.exp(bisect(lambda y: N(hat) - c/2/n - N(np.exp(y)), np.full_like(w, -700.), np.log(hat)))
        h = k(a1) - w
        L = np.minimum(h, 1e300)
        b0 = bisect(lambda y: L - np.expm1(y) + y, np.zeros_like(w), -L - 1)
        b1 = bisect(lambda y: L - np.expm1(y) + y, np.zeros_like(w), np.log1p(2*L) + 2)
        low = lambda y: np.where(y < -20, np.exp(np.maximum(lam*(y + np.log(lam)) - gammaln(lam + 1), -700)),
                                 gammainc(lam, lam*np.exp(np.maximum(y, -700))))
        mean = np.sum(d*(low(b0) + gammaincc(lam, lam*np.exp(b1))))
        # scale with theta_0 = 1: N(hat) - N(a1) + xbar - a1 = c/2n, psi(a1) = log xbar - w
        def G(y):
            z = y - w
            A = np.exp(bisect(lambda u: z - digamma(np.exp(u)), np.full_like(w, -700.), np.full_like(w, 60.)))
            return N(hat) - N(A) + np.exp(y) - A - c/2/n
        y0 = bisect(G, np.minimum(w - np.exp(c/2/n + 2)*(1 + 1/hat), np.log(hat) - 1), np.log(hat))
        y1 = bisect(lambda y: -G(y), np.log(hat), np.log(hat + 3*c/n + 20 + 5*np.sqrt(hat*(c/n + 1))))
        low2 = np.where(y0 < -20, np.exp(np.maximum(lam*(np.minimum(y0, 0) + np.log(n)) - gammaln(lam + 1), -700)),
                        gammainc(lam, n*np.exp(np.maximum(y0, -700))))
        scale = np.sum(d*(low2 + gammaincc(lam, n*np.exp(y1))))
        out.append((mean, scale))
    return np.array(out)


def table(n):
    cs = np.array([.5, 5.991465*n/(n - 1), 25.])
    shapes = np.array([1e-3, .01, .1, 1., 20.])
    return n, cs, shapes, np.array([exact(n, a, cs) for a in shapes])


def direct(n, a, reps=8000):
    """Separate code: maximize the two-parameter likelihood over the shape on a grid, scale = 1 and mean = a."""
    g = np.random.default_rng(7)
    lx = np.log(g.gamma(a + 1, size=(reps, n))) + np.log(g.random((reps, n)))/a
    S, L = np.exp(lx).sum(1)[:, None], lx.sum(1)[:, None]
    def peak(f):
        lo, hi = np.full((reps, 1), np.log(a) - 12), np.full((reps, 1), np.log(a) + 14)
        for _ in range(12):
            y = lo + (hi - lo)*np.linspace(0, 1, 21)
            v = f(np.exp(y))
            i = v.argmax(1)[:, None]
            c, h = np.take_along_axis(y, i, 1), (hi - lo)/20
            lo, hi = c - h, c + h
        return v.max(1)
    full = peak(lambda al: -n*gammaln(al) - n*al*np.log(S/n/al) + al*L - n*al)
    scale = peak(lambda al: -n*gammaln(al) + al*L - S)
    mean = peak(lambda al: -n*gammaln(al) - n*al*np.log(a/al) + al*L - S*al/a)
    return 2*(full - mean), 2*(full - scale)


def main():
    only = "lemma" in sys.argv
    print("(S) boxes, slack:", large_shape_box(), " comparison function, slack:", knee_slack())
    poly = large_shape_polynomial()
    print("(S) polynomial, smallest Bernstein coefficients:", poly)
    a60 = small_shape(60, 1.31)
    print("(L) at n = 60 holds up to a =", a60)
    assert large_shape_box() > 0 and knee_slack() > 0 and min(poly) > 0 and a60 >= 1.3
    with Pool(4) as pool:
        for n, wn, aL, W, pts, slack in pool.imap(middle, range(59, 1, -1)):
            if n in (2, 3, 5, 10, 20, 40, 59):
                print(f"n={n}: w from {wn:.4f} to {W:.2f} (a_L={aL:.4f}), {pts} points, smallest relative slack {slack:.2e}")
            assert slack > 1e-9, n
        print("Lemma 1 checked for n = 2..59")
        if only:
            return
        print("exact P(D>c) / exp(-c(n-1)/2n); columns c = .5, 5.99n/(n-1), 25; mean then scale")
        for n, cs, shapes, P in pool.imap(table, (2, 5, 20)):
            R = P/np.exp(-cs*(n - 1)/2/n)[None, :, None]
            for a, r in zip(shapes, R):
                print(f"  n={n:<3d} shape={a:<6g}", np.round(r[:, 0], 4), np.round(r[:, 1], 4))
            assert R.max() < 1 + 1e-6
    n, a = 5, .1
    cs = np.array([3.841459, 5.991465*n/(n - 1)])
    print("n=5, shape .1, direct fits against quadrature (mean, scale; c = 3.84, 7.49):")
    print("  ", [np.round((x[:, None] > cs).mean(0), 4) for x in direct(n, a)], np.round(exact(n, a, cs).T, 4))


if __name__ == "__main__":
    main()
