"""Correlations and cutoffs for survey.md: coefficients that vary along a regular face.

Each chart is a log density f(x, b, eta) with the face at b = 0. The printed rho is the limit correlation
between the unrestricted efficient estimates of a coefficient and of b. Scores are finite differences
(Richardson in b), expectations are quadrature or sums. Needs numpy and scipy; a few seconds.
"""
import numpy as np
from scipy.special import betaln, gammaln as lg, kve, stdtr, xlogy
from scipy.stats import chi2

node, wt = np.polynomial.legendre.leggauss(60)


def line(a, b, panels=60):
    e = np.linspace(a, b, panels + 1)
    h = np.diff(e) / 2
    return ((e[:-1] + h)[:, None] + h[:, None] * node).ravel(), (h[:, None] * wt).ravel()


T, W = line(-30, 30, 150)
REAL = (T, W)                                   # x on the line
POS = (np.exp(T), W * np.exp(T))                # x > 0 through log x
COUNT = (np.arange(4000.), np.ones(4000))


def scores(f, eta, grid, e0=1e-3):
    x, w = grid
    eta = np.asarray(eta, float)
    with np.errstate(all='ignore'):
        f1 = f(x, e0, eta)
        live = f1 + np.log(w) > np.nanmax((f1 + np.log(w))[np.isfinite(f1)]) - 40
        x, w = x[live], w[live]
        f1, f2, f3, f4 = (f(x, k * e0, eta) for k in (1, 2, 3, 4))
        p = np.exp(4 * f1 - 6 * f2 + 4 * f3 - f4) * w
        out = [(-13 * f1 / 3 + 19 * f2 / 2 - 7 * f3 + 11 * f4 / 6) / e0]
        for i in range(len(eta)):
            h = 1e-4 * np.eye(len(eta))[i]
            out.append(sum(c * (f(x, k * e0, eta + h) - f(x, k * e0, eta - h)) / 2e-4
                           for c, k in zip((4, -6, 4, -1), (1, 2, 3, 4))))
    keep = np.isfinite(p) & (p > 1e-17 * np.nanmax(p)) & np.isfinite(out).all(0)
    S, p = np.array(out)[:, keep], p[keep]
    assert abs(p.sum() - 1) < 1e-4, p.sum()
    S = S - (S @ p)[:, None]
    return (S * p) @ S.T


def rho(f, eta, grid, e0=1e-3):
    V = np.linalg.inv(scores(f, eta, grid, e0))
    return V[0, 1:] / np.sqrt(V[0, 0] * np.diag(V)[1:])


def at_edge(r, c):
    """Size at the face for |rho| = r, as in check_faces.py."""
    p, g = np.arccos(min(abs(r), 1)), c / 2
    q = lambda fn, a, b: (b - a) / 2 * np.sum(wt * fn((a + b) / 2 + (b - a) / 2 * node))
    F = (2 * q(lambda x: np.exp(-g / np.tan(x)**2), 0, p)
         + q(lambda x: np.exp(-g * (1 / (np.sin(p) * np.sin(x)) - 1)), p, np.pi / 2) - p)
    return chi2.sf(c, 1) / 2 + chi2.sf(c, 2) / 4 + F * np.exp(-g) / (2 * np.pi)


# ---- charts ----
def gamma_mix(x, b, e):                         # betapr: shape2 = 1/b, scale = theta/b
    p, th, q = e[0], e[1], 1 / b
    return xlogy(p - 1, x * b / th) + np.log(b / th) - (p + q) * np.log1p(x * b / th) - betaln(p, q)


def gb2(x, b, e):                               # shape3-type parameter p, power c, diverging 1/b
    p, c, th, q = e[0], e[1], e[2], 1 / b
    z = b * (x / th)**c
    return np.log(c) - np.log(x) + p * np.log(z) - (p + q) * np.log1p(z) - betaln(p, q)


def burr(x, b, e):
    c, th, k = e[0], e[1], 1 / b
    z = b * (x / th)**c
    return np.log(k * c) - np.log(x) + np.log(z) - (k + 1) * np.log1p(z)


def gompertz(x, b, e):
    return np.log(e[0]) + b * x - e[0] * np.expm1(b * x) / b


def sgomp(x, b, e):
    return np.log(e[0]) - e[0] * x - b * np.exp(-e[0] * x) + np.log1p(-b * np.expm1(-e[0] * x))


def lst(x, b, e):
    z, nu = (x - e[0]) / np.exp(e[1]), 1 / b
    return lg((nu + 1) / 2) - lg(nu / 2) - np.log(nu * np.pi) / 2 - e[1] - (nu + 1) / 2 * np.log1p(z * z / nu)


def std(x, b, e):
    nu = 1 / b
    return lst(x, b, [e[0], e[1] + np.log1p(-2 / nu) / 2])


def st(x, b, e):
    z, nu, a = (x - e[0]) / np.exp(e[1]), 1 / b, e[2]
    return np.log(2) + lst(x, b, e) + np.log(stdtr(nu + 1, a * z * np.sqrt((nu + 1) / (nu + z * z))))


def nig(x, b, e):                               # beta = 1/b; x - mu near inverse Gaussian(D, g)
    mu, D, g = e
    d, gam, be = D * np.sqrt(b), g / np.sqrt(b), 1 / b
    al = np.sqrt(be**2 + gam**2)
    r = np.hypot(d, x - mu)
    # al*r - be*(x-mu) without cancellation
    u = al * r
    return np.log(al * d / np.pi) - np.log(r) + np.log(kve(1, u)) - u + d * gam + be * (x - mu)


def gig(x, b, e):                               # chi = b, face gamma
    la, ps = e
    w = np.sqrt(b * ps)
    return la * np.log(ps / b) / 2 - np.log(2 * kve(la, w)) + w + (la - 1) * np.log(x) - (b / x + ps * x) / 2


def nbm(x, r, m):
    return lg(x + r) - lg(r) - lg(x + 1) + r * np.log(r / (r + m)) + xlogy(x, m / (r + m))


def nbinom(x, b, e):
    return nbm(x, 1 / b, e[0])


def bnbinom(x, b, e):
    r, be = e[0], 1 / b
    al = e[1] / b
    return lg(r + x) - lg(r) - lg(x + 1) + betaln(al + r, be + x) - betaln(al, be)


def bbinom(x, b, e):
    a, n = e[0], 1 / b
    be = e[1] / b
    with np.errstate(all='ignore'):
        v = lg(n + 1) - lg(x + 1) - lg(n - x + 1) + betaln(x + a, n - x + be) - betaln(a, be)
    return np.where(x < n, v, -np.inf)


def cmp(x, b, e):
    v = x * np.log(e[0]) - b * lg(x + 1)
    return v - np.log(np.exp(v).sum())


def poilog(x, b, e):                            # b = sdlog^2, Gauss-Hermite mixture
    h, w = np.polynomial.hermite_e.hermegauss(40)
    la = e[0] + np.sqrt(b) * h
    return np.log(np.exp(np.outer(x, la) - np.exp(la) - lg(x + 1)[:, None]) @ (w / w.sum()))


def powbend(x, b, e):
    k = x + 1
    v = -e[0] * np.log(k) - b * k
    return v - np.log(np.exp(v).sum())


def sichel(x, b, e):                            # chi = b, face negative binomial; mixture by quadrature
    la, ps = e
    z, wz = np.exp(T), W
    top = np.outer(x + la, T) - (ps + 2) * z / 2 - b / (2 * z) + np.log(wz)
    m = top.max(1)
    norm = np.log(np.exp(la * T - ps * z / 2 - b / (2 * z)) @ wz)
    return m + np.log(np.exp(top - m[:, None]).sum(1)) - lg(x + 1) - norm


SMALL = (np.arange(160.), np.ones(160))
CASES = [
    ('betapr -> gamma', gamma_mix, POS, ['shape1', None], [(p, 1) for p in (1, 3, 10)]),
    ('gb2 -> trgamma', gb2, POS, ['shape', 'power', None], [(p, 1, 1) for p in (1, 3, 10)]),
    ('burr -> weibull', burr, POS, ['shape2', None], [(1, 1)]),
    ('gompertz -> exp', gompertz, POS, ['a'], [(1,)]),
    ('sgomp -> exp', sgomp, POS, ['b'], [(1,)]),
    ('lst -> norm', lst, REAL, ['mu', 'sigma'], [(0, 0)]),
    ('std -> norm', std, REAL, ['mean', 'sd'], [(0, 0)]),
    ('st -> sn', st, REAL, ['xi', 'omega', 'alpha'], [(0, 0, a) for a in (1, 2, 4)]),
    ('nig -> translated IG', nig, line(-2, 60, 300), ['mu', None, None], [(0, D, 1) for D in (3, 6)]),
    ('gig -> gamma', gig, POS, ['lambda', 'psi'], [(l, 2) for l in (3, 5, 10)]),
    ('nbinom -> pois (mean)', nbinom, SMALL, ['mean'], [(m,) for m in (.5, 3)]),
    ('bnbinom -> nbinom', bnbinom, SMALL, ['size', None], [(r, 1) for r in (.5, 2, 5)]),
    ('bbinom -> nbinom', bbinom, SMALL, ['alpha', None], [(r, 1) for r in (.5, 2, 5)]),
    ('cmp -> geom', cmp, SMALL, ['lambda'], [(l,) for l in (.2, .5, .8)]),
    ('poilog -> pois', poilog, SMALL, ['meanlog'], [(np.log(m),) for m in (.3, 1, 5, 20)]),
    ('powbend -> zeta', powbend, COUNT, ['s'], [(s,) for s in (5, 7)]),
    ('sichel -> nbinom', sichel, SMALL, ['lambda', 'psi'], [(l, 1) for l in (2, 3, 5)]),
]


def fkml_corner():
    """Two faces, both FKML shapes at the fitted lower bound -1: size of 3.84 and worst-case cutoff."""
    from polyhedra import size
    t, w = line(-36, 36, 200)
    u, v = 1 / (1 + np.exp(-t)), 1 / (1 + np.exp(t))
    p = w * u * v
    g = lambda y, l: np.expm1(l * np.log(y)) / l
    dg = lambda y, l: (g(y, l + 1e-5) - g(y, l - 1e-5)) / 2e-5
    a = -1.
    Q, q, q2 = g(u, a) - g(v, a), u**(a - 1) + v**(a - 1), (a - 1) * (u**(a - 2) - v**(a - 2))
    # log f = -log(sigma q(u)), with u moving by -Q_theta / q
    S = np.array([q2 / q**2, -1 + q2 * Q / q**2,
                  -u**(a - 1) * np.log(u) / q + q2 * dg(u, a) / q**2,
                  -v**(a - 1) * np.log(v) / q - q2 * dg(v, a) / q**2])
    S -= (S @ p)[:, None]
    J = (S * p) @ S.T
    R = np.linalg.cholesky(J).T                 # z = R h is standard, h = (mu, log sigma, a, b)
    N = np.linalg.inv(R)                        # row i is the functional h_i of z
    N /= np.linalg.norm(N, axis=1)[:, None]
    print('fkml corner: correlations of (mu, log sigma, a, b)')
    print(np.round(N @ N.T, 3))
    for i, name in ((0, 'mu'), (1, 'sigma'), (2, 'a')):
        B = np.linalg.qr(np.c_[N[i], np.eye(4)])[0].T       # rotate the interest to coordinate 0
        B[0] *= np.sign(B[0] @ N[i])
        faces = N[2:] @ B.T
        sizes = {(x, y): size(faces, np.array([x, y]), 3.8415, 100000) for x in (0, .5, 1, 2) for y in (0, .5, 1, 2)}
        k = max(sizes, key=sizes.get)
        print(f"  {name}: largest simulated size of 3.84 is {sizes[k]:.4f} at distances {k}; at the corner {sizes[0, 0]:.4f}")
        if name == 'sigma':
            print('  sigma: size at the corner of the cutoffs 4.23, 4.4, 4.5, 6.25:',
                  *(round(size(faces, np.zeros(2), c, 400000), 4) for c in (4.231, 4.4, 4.5, 6.25)))


if __name__ == '__main__':
    print('face                     truth           coefficient: rho, size of 3.84')
    for name, f, grid, labels, truths in CASES:
        for eta in truths:
            out = []
            for e0 in (1e-3, 5e-4):
                try:
                    out.append(rho(f, eta, grid, e0))
                except (AssertionError, np.linalg.LinAlgError) as err:
                    out.append(np.full(len(eta), np.nan))
                    print('   failed', name, eta, err)
            r, gap = out[0], np.abs(out[0] - out[1]).max()
            print(f"{name:<24} {str(tuple(round(float(v), 2) for v in eta)):<15}",
                  '; '.join(f"{l}: {v:+.3f}, {max(at_edge(v, 3.8415), .05):.4f}" for l, v in zip(labels, r) if l),
                  '' if gap < 2e-3 else f'  UNSTABLE {gap:.3f}')
    fkml_corner()
