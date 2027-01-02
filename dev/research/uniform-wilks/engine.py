"""The numerical engine: from limit experiments and a function of the parameters to a uniform cutoff.

By Theorem 27 (interest.md) the Wilks statistic tends to D(F) = 2 {sup_H l - sup_F l}. Here l is the limit of the
log-likelihood, H the limit of the model and F the limit of the level set through the truth.

  quantile(limit, null), size(limit, null, cutoff)   one limit experiment
  cutoff(family, function)                           worst case over the limits of a family

Each returns Result(value, method, error, ...). The error is a standard error for "simulation", the change when the
nodes are halved for "quadrature", and 0 for "exact" formulas. The worst case is a numerical search, not a proof.
Where a limit null cannot be derived the engine raises Refuse. Run the file for the table and the self-checks.
"""
import os
os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
os.environ.setdefault("OMP_NUM_THREADS", "1")
from collections import namedtuple
from functools import lru_cache
from itertools import combinations

import numpy as np
from scipy.integrate import quad
from scipy.linalg import null_space
from scipy.optimize import brentq, minimize, minimize_scalar
from scipy.special import gammaincinv, gammaln, log_ndtr, ndtr
from scipy.stats import chi2, gamma, norm

import check_knee_cutoffs as lost_knee

# Coordinates are ordered (t, x). t is Gaussian with l = t'G - t'info t/2, G ~ N(0, info), on normals @ t >= -delta.
# x has one entry per wall, l = x for x <= E with E standard exponential, or one entry for a knee (name, lam), the
# middle row of Theorem 28. All parts are independent. A null is "point" or a matrix A, meaning A @ (t, x) = 0.
# lost = (family, mu) is part 1 of Theorem 33 (lost-knee.md), with t = delta and x = (S, W - mu). A third entry picks
# other random numbers. Its part 2, mu = infinity, is Limit(np.eye(3)).
Limit = namedtuple("Limit", "info normals delta walls knee lost", defaults=(np.zeros((0, 0)), (), (), 0, None, None))
Result = namedtuple("Result", "value method error worst note", defaults=("", ""))
Law = namedtuple("Law", "method tail")                     # tail(c) = (P(D > c), its error)

# r_0 of Theorem 28 and its derivative. A new family with a vanishing index needs one line here.
KNEES = {"gamma": (lambda y: np.exp(np.minimum(-y, 600)), lambda y: -np.exp(np.minimum(-y, 600))),
         "lomax": (lambda y: np.maximum(-y, 0) + np.log1p(np.exp(-np.abs(y))), lambda y: -1 / (1 + np.exp(np.minimum(y, 700)))),
         "exgauss": (lambda y: -log_ndtr(y), lambda y: -np.exp(-y * y / 2 - log_ndtr(y)) / np.sqrt(2 * np.pi))}
DRAWS = {"knee": 20000, "polyhedron": 200000, "lost": 10000}
node, weight = np.polynomial.legendre.leggauss(48)


class Refuse(ValueError):
    """The engine does not know the limit null, or has no method for the limit."""


def gauss(f, a, b):
    return (b - a) / 2 * np.sum(weight * f((a + b) / 2 + (b - a) / 2 * node))


def exact(f):
    return Law("exact", lambda c: (float(f(c)), 0.0))


# ---------------------------------------------------------------- laws of D
def kappa(c, N):
    """Theorem A (faces.md): the sharp tail bound for m faces and a null of codimension k, N = m + k."""
    return (chi2.sf(c, N - 2) if N > 2 else 0) / 4 + chi2.sf(c, N - 1) / 2 + chi2.sf(c, N) / 4


def one_face(phi, delta, c):
    """Tail of the planar variable of Proposition B (faces.md): the null meets the face at the angle phi, cos phi = |rho|,
    and the truth is at distance delta from the face. At phi = 0 the null is parallel to the face, which is not the
    limit phi -> 0: that one is kappa(c, 2)."""
    s, k, q = np.sin(phi), np.cos(phi), np.sqrt(c)
    if phi < 1e-7:                                         # the situation of Proposition 3
        return norm.sf(q) + norm.sf(q if q <= delta else (c + delta**2) / (2 * delta) if delta else np.inf)
    if delta == 0:                                         # D = |G|^2 h(angle), and |G|^2 / 2 is exponential
        e = lambda h: np.exp(-c / 2 / np.maximum(h, 1e-300))
        parts = [gauss(lambda x: e(np.sin(x)**2), 0, np.pi / 2), (np.pi / 2 - phi) * e(1.0),
                 gauss(lambda x: e(np.cos(x)**2), 0, np.pi / 2), gauss(lambda x: e(np.sin(x)**2), 0, phi),
                 gauss(lambda x: e(np.sin(x)**2), 0, phi), gauss(lambda x: e(s * np.sin(2 * x - phi)), phi, np.pi / 2)]
        return sum(parts) / (2 * np.pi)
    def given(a):                                          # Step 1 there: a is the position along the null
        if a >= 0:
            return norm.sf(q) + norm.sf(q if q <= a * s / k else (np.hypot(q, a) - a * k) / s)
        up = np.sqrt(c - a * a) if -a <= q * k else (q + a * k) / s
        return norm.sf(up) + norm.sf((q - a * k) / s)
    t = delta / s
    cuts = sorted({t - 9, t + 9} | {v for v in (0, -q * k, -q * k - 9 * s, q * k / s) if t - 9 < v < t + 9})
    return sum(quad(lambda a: norm.pdf(a - t) * given(a), *ab, epsabs=1e-11)[0] for ab in zip(cuts, cuts[1:]))


def slanted_wall(g, c):
    """Null x = g d for one wall and one standard Gaussian d. Given E, D <= c is an interval for Z (see envelope);
    its two ends are linear in E, and E Phi(E/g + m) = Phi(m) + exp(gm + g^2/2) Phi(-m - g)."""
    J = lambda m: ndtr(m) + np.exp(g * m + g * g / 2 + log_ndtr(-m - g))
    q = np.sqrt(c)
    return J(-q if q <= g else -(g * g + c) / (2 * g)) + 1 - J(q)


def two_walls(a, c):
    """Null a_1 x_1 + a_2 x_2 = 0, no Gaussian part. Opposite signs: chi2_2. Same sign: D = 2 (E_2 + r E_1)."""
    r = min(abs(a)) / max(abs(a))
    if a[0] * a[1] <= 0:
        return np.exp(-c / 2)
    return chi2.sf(c, 4) if r > 1 - 1e-7 else (np.exp(-c / 2) - r * np.exp(-c / (2 * r))) / (1 - r)


def plus_chi2(law, j):
    """The law of D + chi2_j, independent."""
    if j == 0:
        return law
    th, w = np.pi / 4 * (node + 1), np.pi / 4 * weight
    def tail(c):
        y = np.sqrt(c) * np.sin(th)
        mass = w * np.sqrt(c) * np.cos(th) * 2 * y * chi2.pdf(y * y, j)
        p, e = np.array([law.tail(c - v) for v in y * y]).T
        return chi2.sf(c, j) + mass @ p, mass @ e
    return Law("quadrature" if law.method == "exact" else law.method, tail)


def polyhedron(d, w, A, faces, delta):
    """Any number of faces and walls: both suprema are concave quadratic programs, solved for all draws at once by
    going through the sets of active constraints and keeping the solution with the right signs."""
    n, rng = DRAWS["polyhedron"], np.random.default_rng(7)
    lin = np.c_[rng.standard_normal((n, d)), np.ones((n, w))]
    C = np.block([[-faces, np.zeros((len(faces), w))], [np.zeros((w, d)), np.eye(w)]])
    bound = np.c_[np.tile(delta, (n, 1)), rng.standard_exponential((n, w))]
    Q = np.diag(np.r_[np.ones(d), np.zeros(w)])
    def sup(eq):
        best, k = np.full(n, -np.inf), len(eq)
        for r in range(len(C) + 1):
            for S in map(list, combinations(range(len(C)), r)):
                B = np.r_[eq, C[S]]
                K = np.block([[Q, B.T], [B, np.zeros((len(B), len(B)))]])
                if np.linalg.matrix_rank(K, tol=1e-10) < len(K):
                    continue
                sol = np.c_[lin, np.zeros((n, k)), bound[:, S]] @ np.linalg.inv(K).T
                v, mult = sol[:, :d + w], sol[:, d + w + k:]
                ok = (v @ C.T <= bound + 1e-7).all(1) & (mult >= -1e-7).all(1)
                best = np.where(ok, np.maximum(best, (v * lin).sum(1) - (v[:, :d]**2).sum(1) / 2), best)
        assert np.isfinite(best).all()
        return best
    D = 2 * (sup(np.zeros((0, d + w))) - sup(A))
    assert D.min() > -1e-5
    def tail(c):
        p = np.mean(D > c)
        return p, np.sqrt(max(p * (1 - p), 1 / n) / n)
    return Law("simulation", tail)


# A knee on a slanted null. Let q(x) = max l - l(x) >= 0, convex with minimum at the knee's own maximizer, and let the
# null be x = g d with Gaussian part Z d - d^2/2. Then D/2 = min_d {(d - Z)^2/2 + q(g d)}, a convex function of Z. At
# its minimizer Z = d + g q'(x) and D/2 = q + g^2 q'^2/2. So given the knee, {D <= c} is an interval for Z (envelope).
def gamma_knee(lam, g, j):
    """The gamma: l(x) = lam x - R (e^x - 1) with R ~ Gamma(lam), so q = lam (e^y - 1 - y) at y = x - log(lam / R)."""
    q, dq = lambda y: lam * (np.expm1(y) - y), lambda y: lam * np.expm1(y)
    def ends(c):
        f = lambda y: q(y) + (g * dq(y))**2 / 2 - c / 2
        return brentq(f, -c / lam - 3, 0), brentq(f, 0, np.log1p(c / lam) + 2)
    if g == 0 and j == 0:                                  # D_lambda of gamma.md, where x = 0
        return exact(lambda c: 1 - np.diff(gamma.cdf(lam * np.exp(ends(c)), lam))[0])
    def centre(N):                                         # log(lam / R) at the midpoints of N equal probability cells
        u = (np.arange(N) + .5) / N
        small = (np.log(u) + gammaln(1 + lam)) / lam       # P(R < r) = r^lam / Gamma(1 + lam) (1 + O(r))
        return np.log(lam) - np.where(small < -20, small, np.log(np.maximum(gammaincinv(lam, u), 1e-300)))
    grids = centre(4000), centre(2000)
    def tail(c):
        if g == 0:
            p = [np.mean(chi2.sf(c - 2 * q(-m), j)) for m in grids]
        else:
            lo, hi = ends(c)
            p = [np.mean(1 - ndtr((m + hi) / g + g * dq(hi)) + ndtr((m + lo) / g + g * dq(lo))) for m in grids]
        return p[0], abs(p[0] - p[1])
    law = Law("quadrature", tail)
    return law if g == 0 else plus_chi2(law, j)


@lru_cache(maxsize=None)
def knee_table(name, lam, m=40):
    """For draws of the Poisson process of Theorem 28: x, q and q' on a grid either side of the maximizer, and q(0)."""
    r, dr = KNEES[name]
    n, rng, top = DRAWS["knee"], np.random.default_rng([11, list(KNEES).index(name), round(1e6 * lam)]), 14 + 16 / lam
    count = rng.poisson(lam * (top + 14), n)               # thinning on [-14, top]; beyond top no point matters
    z = rng.uniform(-14, top, (n, count.max()))
    live = (np.arange(z.shape[1]) < count[:, None]) & (rng.random(z.shape) < np.exp(-r(z)))
    z = np.sort(np.where(live, z, np.inf), axis=1)[:, :live.sum(1).max()]
    l = lambda x: lam * x - np.where(np.isfinite(z), r(z - x[:, None]), 0).sum(1)
    dl = lambda x: lam + np.where(np.isfinite(z), dr(z - x[:, None]), 0).sum(1)
    def bisect(f, lo, hi, steps=28):                       # f is positive at lo and negative at hi
        for _ in range(steps):
            mid = (lo + hi) / 2
            up = f(mid) > 0
            lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
        return (lo + hi) / 2
    first = np.where(np.isfinite(z[:, 0]), z[:, 0], top)
    best = bisect(dl, np.full(n, -20 - 20 / lam), first + 30)
    high = l(best)
    lo = bisect(lambda x: l(x) - high + 12, best, np.full(n, -60 - 40 / lam), 16)
    hi = bisect(lambda x: l(x) - high + 12, best, first + 60, 16)
    u = (np.arange(m + 1) / m)**2
    x = np.c_[best[:, None] + (lo - best)[:, None] * u[::-1], best[:, None] + (hi - best)[:, None] * u[1:]]
    q, dq = np.array([(high - l(v), -dl(v)) for v in x.T]).transpose(1, 2, 0)
    return x, np.maximum(q, 0), dq, high - l(np.zeros(n))


def poisson_knee(name, lam, g, j):
    """A knee with general r_0: simulated points, the Gaussian part integrated out exactly (envelope above)."""
    x, q, dq, at0 = knee_table(name, lam)
    mid, rows = x.shape[1] // 2, np.arange(len(x))
    root = np.sqrt(q + (g * dq)**2 / 2)
    def end(level, side):
        i = np.arange(mid, -1, -1) if side < 0 else np.arange(mid, x.shape[1])
        k = np.clip((root[:, i] <= level).sum(1), 1, mid)
        a, b = i[k - 1], i[k]
        w = (level - root[rows, a]) / (root[rows, b] - root[rows, a])
        mix = lambda v: v[rows, a] + w * (v[rows, b] - v[rows, a])
        return mix(x) / g + g * mix(dq)
    def tail(c):
        if g == 0:
            p = chi2.sf(c - 2 * at0, j) if j else (2 * at0 > c) * 1.0
        else:
            s = np.sqrt(c / 2)
            p = 1 - ndtr(end(s, 1)) + ndtr(end(s, -1))
        return p.mean(), max(p.std(), 1 / np.sqrt(len(p))) / np.sqrt(len(p))
    law = Law("simulation", tail)
    return law if g == 0 else plus_chi2(law, j)


@lru_cache(maxsize=4)
def lost_table(lost, e, free):
    """D for the point null and for e . x = 0, or if free D on a grid of t = e . x, from samples of the Poisson process."""
    name, mu, stream = (*lost, 0)[:3]
    f = lost_knee.FAMILIES.index(name)
    seed = int(np.random.SeedSequence([f, round(1e6 * mu), stream]).generate_state(1, np.uint64)[0])
    return (lost_knee.profiles if free else lost_knee.nulls)(f, mu, DRAWS["lost"], seed, e)


def slanted(t, D, g, c):
    """P(min_t {D(t) + (Z + g t)^2} > c) for each row. Each t with D(t) <= c covers an interval of Z. Neighbours overlap, so
    a run of them covers one interval, and two runs leave a gap if they do not meet. sqrt(D) is linear between the nodes."""
    fine = lambda v: np.stack([v[:, :-1] + k / 3 * np.diff(v) for k in range(3)], 2).reshape(len(v), -1)
    x, z = fine(np.sqrt(np.minimum(D, 400))), -g * fine(t)
    ok, half = x * x <= c, np.sqrt(np.maximum(c - x * x, 0))
    lo, hi = np.where(ok, z - half, np.inf), np.where(ok, z + half, -np.inf)
    i, k = np.nonzero(ok[:, 1:] != ok[:, :-1])             # where D crosses c
    end = z[i, k] + (np.sqrt(c) - x[i, k]) / (x[i, k + 1] - x[i, k]) * (z[i, k + 1] - z[i, k])
    for at in (k, k + 1):
        lo[i, at], hi[i, at] = np.where(ok[i, at], np.minimum(lo[i, at], end), np.inf), np.where(ok[i, at], np.maximum(hi[i, at], end), -np.inf)
    left, right = np.minimum.accumulate(lo, 1), np.maximum.accumulate(hi[:, ::-1], 1)[:, ::-1]
    p = 1 - ndtr(right[:, 0]) + ndtr(left[:, -1])
    gap = ok[i, k] & np.isfinite(right[i, k + 1])          # z decreases in t, so later runs lie lower
    np.add.at(p, i[gap], np.maximum(ndtr(left[i, k]) - ndtr(right[i, k + 1]), 0)[gap])
    return p


def lost(limit, G, X):
    """The null G t + X x = 0 in the limit of Theorem 33. The Gaussian part is integrated out exactly."""
    k, j, e, g = len(X), 0, (1., 0.), None
    if k == 2:                                             # the null is a line: (s, w) held, or in the plane delta = 0
        v = null_space(np.c_[G, X])[:, 0]
        if np.linalg.norm(v[1:]) > 1e-9:
            if abs(v[0]) > 1e-9:
                raise Refuse("two conditions that tie the index to the knee")
            k, j, e = 1, 1, (-v[2], v[1])
    elif k == 1:
        e, g = X[0], np.linalg.norm(X[0]) / abs(G[0, 0]) if abs(G[0, 0]) > 1e-9 * np.abs(X).max() else None
    e = np.array(e) / np.linalg.norm(e)
    e = tuple(float(v) for v in np.where(np.abs(e) < 1e-9, 0, e))
    table = lost_table(limit.lost, e, g is not None)
    def tail(c):
        if g is not None:
            p = slanted(*table, g, c)
        else:
            D = table[:, int(k == 1)]
            p = chi2.sf(c - D, j + (k == 3)) if j + (k == 3) else (D > c) * 1.
        return p.mean(), max(p.std(), 1 / np.sqrt(len(p))) / np.sqrt(len(p))
    return Law("simulation", tail)


def law(limit, null):
    """Reduce (limit, null) to a law above. Parts that the null does not touch cancel."""
    if bool(limit.walls) + bool(limit.knee) + bool(limit.lost) > 1:
        raise Refuse("walls and a knee, or two knees, in one limit")
    d, w = len(limit.info), limit.walls + bool(limit.knee) + 2 * bool(limit.lost)
    if isinstance(null, str) and null != "point":
        raise Refuse(f"unknown null {null!r}")
    A = np.eye(d + w) if isinstance(null, str) else np.atleast_2d(np.asarray(null, float))
    if A.shape[1] != d + w or not np.isfinite(A).all():
        raise Refuse(f"a null needs finite rows of {d + w} coefficients")
    A = A / np.maximum(np.abs(A).max(1, keepdims=True), 1e-300)
    if np.linalg.matrix_rank(A, tol=1e-9) < len(A):
        raise Refuse("the gradients of the null are zero or dependent, so the limit null is not this linear space")
    L, k = np.linalg.cholesky(limit.info) if d else np.zeros((0, 0)), len(A)
    std = lambda M: np.linalg.solve(L, np.reshape(M, (-1, d)).T).T if d else np.zeros((len(M), 0))
    G, X = std(A[:, :d]), A[:, d:]                         # in coordinates with unit information
    near = np.isfinite(limit.delta) if len(limit.normals) else []
    faces = std(np.asarray(limit.normals, float)[near]) if np.any(near) else np.zeros((0, d))
    scale = np.linalg.norm(faces, axis=1)
    faces, delta = faces / scale[:, None], np.asarray(limit.delta, float)[near] / scale if len(faces) else np.zeros(0)
    if len(faces) == 0 and not X.any():
        return exact(lambda c: chi2.sf(c, k))              # Wilks
    if limit.lost:
        if d != 1 or len(faces):
            raise Refuse("a lost knee needs one Gaussian coordinate and no faces")
        return lost(limit, G, X)
    if len(faces) == 1 and not X.any():                    # Theorem 2, and the same reduction for k > 1
        W = np.linalg.qr(G.T)[0]
        phi = np.arctan2(np.linalg.norm(faces[0] - W @ (W.T @ faces[0])), np.linalg.norm(W.T @ faces[0]))
        return plus_chi2(Law("quadrature", lambda c: (one_face(phi, delta[0], c), 1e-9)), k - 1)
    if len(faces) == 0 and w == 1:
        keep = null_space(X.T)                             # k - 1 rows without x, and one row g.t + x = 0
        pure, row = keep.T @ G, np.linalg.lstsq(X.T, np.ones(1), rcond=None)[0] @ G
        if len(pure):
            row = row - np.linalg.pinv(pure) @ pure @ row
        g = np.linalg.norm(row)
        g = 0.0 if g < 1e-9 else g
        if limit.knee and limit.knee[0] == "gamma":
            return gamma_knee(limit.knee[1], g, k - 1)
        if limit.knee:
            return poisson_knee(*limit.knee, g, k - 1)
        return plus_chi2(exact(lambda c: slanted_wall(g, c)), k - 1) if g else exact(lambda c: chi2.sf(c, k + 1))
    if limit.knee:
        raise Refuse("a knee together with faces")
    if len(faces) == 0 and k == d + w:
        return exact(lambda c: chi2.sf(c, d + 2 * w))      # everything fixed
    if d == 0 and w == 2:
        return exact(lambda c: two_walls(X[0], c))
    return polyhedron(d, w, np.c_[G, X], faces, delta)


def solve(lw, level):
    f = lambda c: lw.tail(c)[0] - (1 - level)
    if f(1e-9) <= 0:
        return 0.0, 0.0
    c = brentq(f, 1e-9, 100, xtol=1e-5 if lw.method == "simulation" else 1e-9)
    slope = (lw.tail(c - .1)[0] - lw.tail(c + .1)[0]) / .2
    return float(c), float(lw.tail(c)[1] / slope)


def quantile(limit, null, level=.95):
    lw = law(limit, null)
    c, e = solve(lw, level)
    return Result(c, lw.method, e)


def size(limit, null, cutoff):
    lw = law(limit, null)
    p, e = lw.tail(cutoff)
    return Result(float(p), lw.method, float(e))


# ---------------------------------------------------------------- families
# A family is a dict. Its functions take the native parameters, chosen so that they are smooth up to the face.
# That the listed limits are all limits of the family is an input, proved in its chapter or in Theorem 28, not checked here.
#   interior  (map from R^d to the native parameters, box): truths where the limit is regular, l = t'G - t'It/2
#   face      (info(eta), box for log eta): truths (eta, 0), where the second of two native parameters is the distance to a face
#   corner    (knee, map from (log index, log scale) to the native parameters): the index tends to zero, Theorem 28
#   walls     the native parameters are the two ends of the support, and l = x_1 + x_2 with x_i <= E_i
# Function(g, slope, domain): g may return several values. For a corner, slope says how the log scale moves with the log
# index on the level set as the index a tends to 0: "bounded", "1/a", "any" (every limit of sqrt(n) a |slope| is allowed,
# for functions with a fixed x0), or "point" when g fixes both parameters. The first two are compared with g, the others
# are taken on trust and err on the safe side. Truths outside domain are left to the text.
Function = namedtuple("Function", "g slope domain", defaults=(None, None))

expm1_over = lambda u: 1 + u / 2 if abs(u) < 1e-7 else np.expm1(u) / u
log_expm1_over = lambda u: np.log(expm1_over(u)) if u < 1 else u + np.log(-np.expm1(-u) / u)
log1p_over = lambda u: np.where(np.abs(u) < 1e-7, 1 - u / 2, np.log1p(u) / np.where(u == 0, 1, u))
_v = np.concatenate([(a + 1 + node) for a in np.arange(-36., 4, 2)])           # log w, for E over an exponential w
_w, _p = np.exp(_v), np.tile(weight, 20) * np.exp(_v - np.exp(_v))


def gompertz_mean(a, b):
    return np.sum(_p * _w * log1p_over(_w * b / a)) / a


def gamma_log_quantile(t, a, s):
    small = (np.log(-np.expm1(-t)) + gammaln(1 + a)) / a   # P(X < x) = (x/s)^a / Gamma(1 + a) for x far below s
    return np.log(s) + (small if small < -30 else np.log(gammaincinv(a, -np.expm1(-t))))


def quantiles(log_q, slope=None):                          # log_q(t, ...) with P(X > q) = exp(-t)
    return {name: Function(lambda *v, t=np.log(m): log_q(t, *v), slope) for name, m in (("median", 2), ("99% quantile", 100))}


both = Function(lambda *v: np.array(v), "point")
FAMILIES = {
    "normal": dict(interior=(lambda m, s: (m, np.exp(s)), ((-3, 3), (-2, 2))), functions={
        "mean": Function(lambda m, s: m), "SD": Function(lambda m, s: s), "99% quantile": Function(lambda m, s: m + 2.3263 * s),
        "P(X > 1)": Function(lambda m, s: (m - 1) / s), "mean squared": Function(lambda m, s: m * m), "both": both}),
    "weibull": dict(interior=(lambda k, s: (np.exp(k), np.exp(s)), ((-3, 3), (-2, 2))), functions={
        "shape": Function(lambda k, s: np.log(k)), "scale": Function(lambda k, s: np.log(s)),
        "mean": Function(lambda k, s: np.log(s) + gammaln(1 + 1 / k)),
        **quantiles(lambda t, k, s: np.log(s) + np.log(t) / k), "P(X > 1)": Function(lambda k, s: -k * np.log(s)), "both": both}),
    "gamma": dict(interior=(lambda a, s: (np.exp(a), np.exp(s)), ((-3, 4), (-2, 2))),
                  corner=("gamma", lambda a, s: (np.exp(a), np.exp(s))), functions={
        "shape": Function(lambda a, s: np.log(a), "1/a"), "scale": Function(lambda a, s: np.log(s), "bounded"),
        "mean": Function(lambda a, s: np.log(a * s), "bounded"), "variance": Function(lambda a, s: np.log(a * s * s), "bounded"),
        **quantiles(gamma_log_quantile, "1/a"),
        "P(X > 1)": Function(lambda a, s: gamma.logsf(1, a, scale=s) - gamma.logcdf(1, a, scale=s), "any"), "both": both}),
    "lomax": dict(interior=(lambda a, s: (np.exp(a - s), np.exp(-s)), ((-3, 5), (-3, 3))),     # native: a/scale, 1/scale
                  face=(lambda h: np.array([[1, -1], [-1, 2]]) / h**2, (-8, 8)),
                  corner=("lomax", lambda a, s: (np.exp(a - s), np.exp(-s))), functions={
        "index": Function(lambda h, x: x / h, "1/a"), "scale": Function(lambda h, x: x, "bounded"),
        "mean": Function(lambda h, x: h - x, domain=lambda h, x: h > x),       # infinite mean: see lomax.md
        **quantiles(lambda t, h, x: np.log(t / h) + log_expm1_over(t * x / h), "1/a"),
        "P(X > 1)": Function(lambda h, x: -h * log1p_over(x), "any"), "both": both}),
    "gompertz": dict(interior=(lambda a, b: (np.exp(a), np.exp(b)), ((-4, 4), (-4, 4))),       # native: a, b
                     face=(lambda a: np.array([[1, 1], [1, 2]]) / a**2, (-8, 8)), functions={
        "a": Function(lambda a, b: np.log(a)), "b": Function(lambda a, b: b), "mean": Function(lambda a, b: np.log(gompertz_mean(a, b))),
        **quantiles(lambda t, a, b: np.log(t / a * log1p_over(t * b / a))), "P(X > 1)": Function(lambda a, b: -a * expm1_over(b)), "both": both}),
    "uniform": dict(walls=(lambda a, s: (a, a + np.exp(s)), ((-3, 3), (-2, 2))), functions={
        "lower end": Function(lambda a, b: a), "width": Function(lambda a, b: np.log(b - a)), "mean": Function(lambda a, b: (a + b) / 2),
        "median": Function(lambda a, b: (a + b) / 2), "99% quantile": Function(lambda a, b: .01 * a + .99 * b), "both": both}),
}


def jacobian(f, v, h=1e-4, one_sided=()):
    """Derivatives of f at v, one row per value of f. One-sided coordinates only move upward."""
    v, f0 = np.asarray(v, float), lambda u: np.atleast_1d(np.asarray(f(*u), float))
    out = []
    for i, e in enumerate(np.eye(len(v)) * h):
        out.append((4 * f0(v + e) - 3 * f0(v) - f0(v + 2 * e)) / (2 * h) if i in one_sided else (f0(v + e) - f0(v - e)) / (2 * h))
    return np.array(out).T


def check_gradient(g, box, keep):
    """Refuse if a gradient vanishes, or nearly, in the box: then the level sets are not lines at the local scale."""
    def flatness(v, i):                                    # |gradient| / |curvature|, about the distance to a critical point
        v = np.clip(v, *np.transpose(box))
        if not keep(*v):
            return np.inf
        J = jacobian(g, v)[i]
        H = [(jacobian(g, v + e)[i] - jacobian(g, v - e)[i]) / 2e-3 for e in 1e-3 * np.eye(len(v))]
        return np.abs(J).max() / max(np.abs(H).max(), 1e-3 * np.abs(J).max(), 1e-9)
    grid = np.array(np.meshgrid(*(np.linspace(a, b, 7) for a, b in box))).reshape(len(box), -1).T
    grid = np.array([v for v in grid if keep(*v)])
    for i in range(len(jacobian(g, grid[0]))):
        start = min(grid, key=lambda v: flatness(v, i))
        low = minimize(flatness, start, args=(i,), method="Nelder-Mead", options={"maxiter": 60})
        if low.fun < 1e-2:
            raise Refuse(f"the gradient vanishes, or nearly, at {np.round(np.clip(low.x, *np.transpose(box)), 2)}; the null may not be a line there")
    for v in grid:
        sv = np.linalg.svd((J := jacobian(g, v)) / np.abs(J).max(1, keepdims=True), compute_uv=False)
        if sv[-1] < 1e-6:
            raise Refuse(f"the values of the function have dependent gradients at {np.round(v, 2)}")
    return grid


def experiments(family, fn):
    """The limit experiments of a family with the limit null of fn, as (label, Limit, null). Proposition 6 gives the nulls."""
    keep = lambda to: (lambda *v: fn.domain is None or bool(fn.domain(*to(*v))))
    if "interior" in family or "walls" in family:
        to, box = family.get("interior") or family["walls"]
        grid = check_gradient(lambda *v: fn.g(*to(*v)), box, keep(to))
        if "interior" in family:                           # no boundary: only the rank of the null matters
            yield "interior", Limit(np.eye(len(box))), jacobian(lambda *v: fn.g(*to(*v)), grid[0])
        else:                                              # the lower end is a + x_1 w/n, the upper end b - x_2 w/n
            for v in grid:
                yield f"ends {np.round(to(*v), 2)}", Limit(walls=2), jacobian(fn.g, to(*v)) * [1, -1]
    if "face" in family:
        info, box = family["face"]
        normal = np.array([0., 1.])
        points = np.exp(np.linspace(*box, 17))
        if fn.domain:
            points = [h for h in points if fn.domain(h, 0.)]
        J = lambda h: jacobian(fn.g, (h, 0.), 1e-4 * h, (1,))
        value = np.array([np.atleast_1d(fn.g(h, 0.)) for h in points], float)
        if value.shape[1] == 1:
            if np.ptp(value) < 1e-9:                       # one value on the face: Proposition 3
                if abs(J(1.)[0, 1]) < 1e-6:
                    raise Refuse("the function is flat at the face")
                yield "face, null parallel to it", Limit(info(1.), [normal], [0.]), normal
                yield "far from the face", Limit(info(1.), [normal], [np.inf]), normal
                points = []
            else:
                def angle(u):                              # between the null and the face
                    R, h = np.linalg.cholesky(info(np.exp(u))), np.exp(u)
                    p, q = np.linalg.solve(R, J(h)[0]), np.linalg.solve(R, normal)
                    if fn.domain and not fn.domain(h, 0.):
                        return 1.0
                    return abs(p[0] * q[1] - p[1] * q[0]) / max(np.linalg.norm(p) * np.linalg.norm(q), 1e-300)
                at = np.linspace(*box, 65)
                i = int(np.argmin([angle(u) for u in at]))
                low = minimize_scalar(angle, bounds=(at[max(i - 1, 0)], at[min(i + 1, 64)]), method="bounded", options={"xatol": 1e-8})
                if low.fun < 1e-5:
                    raise Refuse(f"the level set touches the face tangentially, or has no gradient, near eta = {np.exp(low.x):.4g}")
                points = [*points, np.exp(low.x)]
        for h in points:
            yield f"face, eta = {h:.3g}", Limit(info(h), [normal], [0.]), J(h)
    if "corner" in family:
        inside = keep(family["corner"][1])(np.log(1e-3), 0.)
        if inside and fn.slope is None:
            raise Refuse("the index can vanish and the function declares no slope there")
        if inside:
            yield from corner(*family["corner"], fn)


def corner(knee, to, fn):
    """Theorem 28 with lam = lim n a and tau = lim sqrt(n) a |slope|. In (d, x) the null is tau d + x = 0."""
    g = lambda *v: fn.g(*to(*v))
    if fn.slope != "point" and len(jacobian(g, (np.log(1e-3), 0.))) > 1:
        raise Refuse("several values that do not fix both parameters in the corner")
    if fn.slope in ("bounded", "1/a"):                     # compare the declaration with the function
        slope = [abs(J[0, 0] / J[0, 1]) if abs(J[0, 1]) > 1e-6 * abs(J[0, 0]) else np.inf
                 for J in (jacobian(g, (np.log(a), 0.)) for a in (1e-3, 1e-4))]
        power = 1.0 if np.inf in slope else np.log10((slope[1] + 1e-6) / (slope[0] + 1e-6))
        if abs(power - (fn.slope == "1/a")) > .2:
            raise Refuse(f"declared slope {fn.slope!r}, but it grows like a^{-power:.2f}")
    elif fn.slope not in ("any", "point"):
        raise Refuse(f"unknown slope {fn.slope!r}")
    taus = {"bounded": [0.], "1/a": [np.inf], "any": [0., .1, .3, .6, 1., 1.5, 3., np.inf], "point": [None]}[fn.slope]
    if fn.slope == "any":
        worst = lambda u: -quantile(Limit(np.eye(1), walls=1), [[np.exp(u), 1]]).value
        taus.append(np.exp(minimize_scalar(worst, bounds=(-3, 3), method="bounded").x))
    for lam in (0, .01, .1, .5, 1, 3):
        limit = Limit(np.eye(1), walls=1) if lam == 0 else Limit(np.eye(1), knee=(knee, lam))
        for tau in taus:                                   # x is lam log(scale) at lam = 0 and log(scale) otherwise
            null = "point" if tau is None else [[1, 0]] if tau == np.inf else [[tau, lam or 1]]
            label = f"n a -> {lam}" + ("" if tau in (None, 0, np.inf) else f", tau = {tau:.3g}")
            if lam == 0 or tau != np.inf:
                yield label, limit, null
    yield "n a -> infinity", Limit(np.eye(2)), "point" if fn.slope == "point" else [[1, 1]]


def cutoff(family, function, level=.95):
    """The largest quantile over the listed limits. Numerical: grids in lam, tau, the place on a face and the truths, with
    a refinement in tau at lam = 0 and in the place on the face. Truths outside the boxes are not looked at, so a supremum
    at their far end is slightly underestimated: 4.2301 for 4.2306 when rho tends to 1 along the face."""
    family = FAMILIES[family] if isinstance(family, str) else family
    fn = family["functions"][function] if isinstance(function, str) else function
    best, count, close = Result(0.0, "exact", 0.0), 0, []
    for label, limit, null in experiments(family, fn):
        lw = law(limit, null)
        p, e = lw.tail(max(best.value, 1e-9))
        count += 1
        if p > 1 - level + 3 * e + 1e-9:                   # clearly worse than the worst so far
            c, e = solve(lw, level)
            best = Result(c, lw.method, e, label)
        elif lw.method == "simulation" and p > 1 - level - 2 * e:
            close.append(label)
    note = f"{count} limits" + ("; truths outside the domain not included" if fn.domain else "") + (f"; not separated by simulation: {', '.join(close)}" if close else "")
    return best._replace(note=note)


# ---------------------------------------------------------------- self-checks
def check(name, got, want, tol):
    if isinstance(got, Result):                            # a simulated number: four standard errors more
        got, tol = got.value, tol + 4 * got.error
    print(f"  {'ok ' if abs(got - want) <= tol else 'BAD'} {name:<60} {got:9.4f}  expected {want:.4f} +- {tol:.2g}")
    assert abs(got - want) <= tol, name


def simulated(limit, null, c):
    """The general simulation, used where a formula exists. The information must be the identity."""
    d, A = len(limit.info), np.atleast_2d(np.array(null, float))
    p, e = polyhedron(d, limit.walls, A, np.reshape(limit.normals, (len(limit.normals), d)), np.array(limit.delta)).tail(c)
    return Result(p, "simulation", e)


def uniform_samples(n=1000, reps=20000):
    """D for uniform samples on (0, 1): the likelihood is width^-n, so D = 2 n log(narrowest null width / range)."""
    rng = np.random.default_rng(3)
    low, high = np.array([(u.min(), u.max()) for u in (rng.random(n) for _ in range(reps))]).T
    null = {"lower end": high, "width": np.ones(reps), "median": 2 * np.maximum(.5 - low, high - .5),
            "99% quantile": np.maximum((.99 - low) / .99, (high - .99) / .01), "b / a on (1, 2)": (1 + high) / 2}
    return {k: 2 * n * np.log(v / (high - low)) for k, v in null.items()}


def checks():
    from survey import at_edge                             # the older code, for comparison only
    one, wall = np.eye(1), Limit(np.eye(1), walls=1)
    face = lambda rho, delta=0.: (Limit(np.eye(2), [[rho, np.sqrt(1 - rho**2)]], [delta]), [[1, 0]])
    knee = lambda name, lam: Limit(one, knee=(name, lam))
    check("regular, one line", quantile(Limit(np.eye(2)), [[1, 2]]).value, 3.8415, 1e-4)
    check("regular, a point in the plane", quantile(Limit(np.eye(2)), "point").value, 5.9915, 1e-4)
    check("one wall, its edge held", quantile(Limit(walls=1), "point").value, 5.9915, 1e-4)
    for rho, c in ((0, 3.84), (.5, 3.84), (.71, 3.85), (.8, 3.86), (.9, 3.92), (.95, 4.00), (.99, 4.13), (1 - 1e-9, 4.23)):
        q = quantile(*face(rho)).value
        check(f"c(rho) at {rho:.3g}, criterion.md", q, c, .0051)
        assert abs(at_edge(rho, q) - .05) < 1e-7 and abs(at_edge(rho, 3) - size(*face(rho), 3).value) < 1e-7
    q = quantile(*face(.9)).value
    check("one face, rho = .9: worst size over distances", max(size(*face(.9, v), q).value for v in (1e-7, .1, .3, 1, 3, 10)), .05, 1e-5)
    check("   at distance .3, simulated", simulated(*face(.9, .3), 4), size(*face(.9, .3), 4).value, 0)
    space = Limit(np.eye(3), [np.array([1, 1, .5]) / 1.5], [.2])
    check("one face, null of codimension 2, simulated", simulated(space, np.eye(3)[:2], 6), size(space, np.eye(3)[:2], 6).value, 0)
    check("two faces, cutoff from Theorem A", brentq(lambda c: kappa(c, 3) - .05, 3, 9), 6.25, .0051)
    nu = [[1, 1e-3 * np.cos(v), 1e-3 * np.sin(v)] for v in (.02, np.pi - .02)]
    check("   its size at a nearly extremal corner", size(Limit(np.eye(3), nu, [0., 0.]), [[1, 0, 0]], 6.2537), .05, .001)

    low = minimize_scalar(lambda g: -quantile(wall, [[g, 1]]).value, bounds=(.2, 5), method="bounded")
    check("slanted line with a wall: largest cutoff", -low.fun, 6.060, .0006)
    check("   at c", low.x, 1.06, .01)
    check("   its size by simulation", simulated(wall, [[1.06, 1]], 6.06), size(wall, [[1.06, 1]], 6.06).value, 0)
    check("gamma, both parameters", quantile(wall, "point").value, 7.8147, 1e-4)
    for lam, q in ((.1, 5.48), (.5, 4.76), (1, 4.41), (2, 4.15), (5, 3.97), (10, 3.91), (50, 3.85)):
        check(f"gamma mean at n a = {lam}, gamma.md", quantile(knee("gamma", lam), [[0, 1]]).value, q, .0051)
    for lam, q in ((.01, 5.97), (.1, 5.57), (1, 4.45)):    # simulated there with 300,000 draws
        check(f"gamma, P(X > x0) at n a = {lam}, c = 1, interest.md", quantile(knee("gamma", lam), [[1, lam]]).value, q, .04)
    for g, j, name in ((0, 0, "x held"), (1, 0, "slanted"), (0, 1, "a point")):
        p, e = poisson_knee("gamma", .5, g, j).tail(5)
        check(f"   size of 5 from Poisson points, n a = .5, {name}", Result(p, "simulation", e), gamma_knee(.5, g, j).tail(5)[0], 0)
    # check_lomax.py poisson: sizes of 5.99 for both parameters and of 6.06 at tau = 1, from 8000 draws
    for lam, old in {.01: (.1118, .0498), .1: (.0876, .0408), .5: (.0715, .0253), 1: (.0607, .0194), 3: (.0548, .0174)}.items():
        for p, null, c, name in zip(old, ("point", [[1, lam]]), (chi2.ppf(.95, 2), 6.06), ("both", "tau = 1")):
            check(f"Lomax at n a = {lam}, {name}: size of {c:.2f}", size(knee("lomax", lam), null, c), p, 4 * np.sqrt(p * (1 - p) / 8000))

    # knee-cutoffs.md: s, w and both held, where each is worst, and the cutoff for every function
    for name, *cells in (("transformed gamma", (4.2, 6.85), (7.6, 6.80), (7.4, 8.37), (7, 9.91)), ("Burr", (2, 6.44), (4.7, 6.95), (4.4, 8.49), (4.2, 9.97)),
                         ("ex-Gaussian", (3.6, 6.47), (8.1, 6.94), (7.8, 8.50), (7.4, 9.98))):
        for (mu, want), what, null in zip(cells, ("S held", "W held", "both held", "a point"), ([[0, 1, 0]], [[0, 0, 1]], np.eye(3)[1:], "point")):
            check(f"lost knee, {name}, n a w = {mu}, {what}", quantile(Limit(one, lost=(name, mu)), null), want, .02)
    for what, null, want in (("S held", [[0, 1, 0]], 3.84), ("a point", "point", 7.81)):
        check(f"   transformed gamma at 40, near the regular limit, {what}", quantile(Limit(one, lost=("transformed gamma", 40)), null), want, .1)
    near = Limit(one, lost=("Burr", 4))
    check("   Burr at 4, nearly W held: size of 6", size(near, [[1e-4, 0, 1]], 6), size(near, [[0, 0, 1]], 6).value, 0)
    check("   Burr at 4, nearly delta held: size of 4", size(near, [[1, 0, 1e-4]], 4).value, chi2.sf(4, 1), 1e-3)
    t, D = lost_table(near.lost, (0., 1.), True)
    Z = np.random.default_rng(5).standard_normal((len(D), 1))
    check("   Burr at 4, W - 4 = 2 delta, drawn on the grid", np.mean((D + (Z + t / 2)**2).min(1) > 5), size(near, [[-2, 0, 1]], 5).value, 4 * np.sqrt(.07 / len(D)))

    def rho(g):                                            # at the unit exponential, signed as in interest.md
        V, J = np.linalg.inv(FAMILIES["gompertz"]["face"][0](1.)), jacobian(g, (1., 0.), 1e-4, (1,))[0]
        return J @ V[1] / np.sqrt(J @ V @ J * V[1, 1])
    for p, want in ((.01, .71), (.1, .69), (.5, .55), (.9, -.15), (.99, -.79), (.999, -.93)):
        check(f"Gompertz rho, {p:.1%} quantile, interest.md", rho(lambda a, b: log1p_over(-np.log1p(-p) * b / a) / a), want, .0051)
    check("Gompertz rho, mean", rho(gompertz_mean), 0, 1e-5)
    check("Gompertz rho, a", rho(lambda a, b: a), -.5**.5, 1e-9)
    far = Function(lambda h, x: -np.log(h) + log_expm1_over(np.log(1000) * x / h), "1/a")
    check("Lomax 99.9% quantile, lomax.md", cutoff("lomax", far).value, 3.95, .0051)

    half = quantile(Limit(walls=2), [[1, .5]]).value
    for name, D in uniform_samples().items():
        c = cutoff("uniform", name).value if name in FAMILIES["uniform"]["functions"] else half
        check(f"uniform samples, n = 1000, {name}: size of {c:.2f}", np.mean(D > c), .05, 4 * np.sqrt(.0475 / len(D)) + 1e-3)
    check("   the last one by the general simulation", simulated(Limit(np.zeros((0, 0)), walls=2), [[1, .5]], half), .05, 0)

    window = lambda a, b: np.exp(-a * .5 * expm1_over(.5 * b)) - np.exp(-a * 2 * expm1_over(2 * b))
    edge = {"face": FAMILIES["gompertz"]["face"]}
    for name, family, fn in (("no slope declared", "gamma", Function(lambda a, s: s)), ("wrong slope", "gamma", Function(lambda a, s: s, "1/a")),
                             ("squared mean", "normal", "mean squared"),
                             ("P(.5 < X < 2) at the face", edge, Function(window, domain=lambda a, b: a < 3)), ("a constant", "weibull", Function(lambda k, s: 1.))):
        try:
            cutoff(family, fn)
        except Refuse as why:
            print(f"  ok  refused: {'gompertz' if family is edge else family}, {name}: {why}")
        else:
            raise AssertionError(name)
    try:
        law(near, [[1, 1, 0], [1, 0, 1]])
    except Refuse as why:
        print(f"  ok  refused: lost knee, {why}")
    else:
        raise AssertionError("lost knee")


if __name__ == "__main__":
    print("95 percent cutoffs, worst case over the limits of each family (numerical)")
    for family, record in FAMILIES.items():
        for name in record["functions"]:
            try:
                r = cutoff(family, name)
                error = "" if r.method == "exact" else f" +- {r.error:.1g}"
                print(f"  {family:<9} {name:<13} {r.value:6.3f}{error:<9} {r.method:<11} worst: {r.worst}; {r.note}")
            except Refuse as why:
                print(f"  {family:<9} {name:<13} refused: {why}")
    print("self-checks")
    checks()
