"""Numerical checks for criterion.md and faces.md. Needs numpy and scipy; under a minute."""
import itertools
import sys

import numpy as np
from scipy.optimize import brentq
from scipy.stats import chi2, norm

rng = np.random.default_rng(1)
node, wt = np.polynomial.legendre.leggauss(80)
C95 = chi2.ppf(.95, 1)
bad = 0


def check(label, got, want, tol):
    global bad
    ok = abs(got - want) <= tol
    bad += not ok
    print(f"{'ok ' if ok else 'BAD'} {label}: {got:.4f}, expected {want:.4f}")


def tail(nu, c):
    return chi2.sf(c, nu) if nu > 0 else float(c < 0)


def kappa(N, c):
    """Worst size with N = faces + dimension of the interest parameter."""
    return tail(N - 2, c) / 4 + tail(N - 1, c) / 2 + tail(N, c) / 4


def cut(f, alpha):
    return brentq(lambda c: f(c) - alpha, .5, 200)


print("faces  size of 3.84  cutoff 90 / 95 / 99, scalar interest")
for m in range(1, 11):
    print(f"{m:<6} {kappa(m + 1, C95):.4f}       ", *(round(cut(lambda c: kappa(m + 1, c), a), 2) for a in (.1, .05, .01)))


# ---- one ray: P(S + D > c) by quadrature, S chi-square with N - 2 degrees of freedom ----
def quad(f, a, b):
    return 0. if b <= a else (b - a) / 2 * np.sum(wt * f((a + b) / 2 + (b - a) / 2 * node))


def one_ray(N, phi, t, c):
    """Grid integration over (a, v) for the plane; exact tail for S."""
    h = .02
    a, v = np.meshgrid(t + np.arange(-8, 8, h) + h / 2, np.arange(-8, 8, h) + h / 2)
    D = v**2 + np.minimum(a, 0)**2 - np.minimum(a * np.sin(phi) + v * np.cos(phi), 0)**2
    T = chi2.sf(c - D, N - 2) if N > 2 else (D > c)
    return np.sum(norm.pdf(a - t) * norm.pdf(v) * T) * h * h


for N in (2, 3, 4, 7, 15):
    for c in (N, cut(lambda c: kappa(N, c), .05)):
        top = max((one_ray(N, p, t, c), p, t) for p in (0, .05, .3, .8, 1.2, np.pi / 2) for t in (0, .3, 1, 3))
        fine = top[0] <= kappa(N, c) + 1.5e-3     # grid error for N = 2, where D > c is a sharp set
        bad += not fine
        print("ok " if fine else "BAD", f"one ray, N={N}, c={c:.2f}: largest {top[0]:.4f} at angle {top[1]:.2f}, "
              f"distance {top[2]}; bound {kappa(N, c):.4f}")


# ---- one face, as a function of the correlation ----
def at_edge(rho, c):
    p, g = np.arccos(abs(rho)), c / 2
    if p == 0:
        return kappa(2, c)
    F = (2 * quad(lambda x: np.exp(-g / np.tan(x)**2), 0, p)
         + quad(lambda x: np.exp(-g * (1 / (np.sin(p) * np.sin(x)) - 1)), p, np.pi / 2) - p)
    return kappa(2, c) + F * np.exp(-g) / (2 * np.pi)


bad += any(at_edge(r, 2.) > kappa(2, 2.) + 1e-12 for r in np.linspace(0, 1, 501))
print("one face  |rho|, size of 3.84, 95 percent cutoff")
for r in (0, .5, .7071, 2 / 7**.5, .8, .9, .95, .99, 1):
    print(f"  {r:.4f}  {max(at_edge(r, C95), .05):.4f}  {cut(lambda c: max(at_edge(r, c), chi2.sf(c, 1)), .05):.2f}")


# ---- simulated polyhedra, projection by enumerating active faces ----
def dist2(G, A, b):
    best = np.full(len(G), np.inf)
    for r in range(len(A) + 1):
        for S in map(list, itertools.combinations(range(len(A)), r)):
            P = G - (G @ A[S].T + b[S]) @ np.linalg.pinv(A[S] @ A[S].T) @ A[S] if S else G
            ok = (P @ A.T >= -b - 1e-9).all(1)
            best = np.minimum(best, np.where(ok, ((G - P)**2).sum(1), np.inf))
    return best


def size(nu, b, c, n):
    """nu: unit face normals, truth at the origin, slacks b >= 0; interest is the first coordinate."""
    G = rng.standard_normal((n, nu.shape[1]))
    g, u = G.copy(), nu.copy()
    g[:, 0] = u[:, 0] = 0
    return np.mean(G[:, 0]**2 + dist2(g, u, b) - dist2(G, nu, b) > c)


nu = np.array([[.95, np.sqrt(1 - .95**2), 0, 0, 0]])
check("one face in five dimensions, rho=.95", size(nu, np.zeros(1), C95, 400000), at_edge(.95, C95), .0015)
for m in (2, 3):
    c = cut(lambda c: kappa(m + 1, c), .05)
    o = np.ones(m) / m**.5
    U = np.linalg.inv(o + .01 * (np.eye(m) - np.outer(o, o)))
    nu = np.c_[np.ones(m), 1e-3 * U / np.linalg.norm(U, axis=1)[:, None]]
    nu /= np.linalg.norm(nu, axis=1)[:, None]
    check(f"{m} faces, extremal construction", size(nu, np.zeros(m), c, 400000), .05, .0015)
    top = 0
    for _ in range(80):
        nu = rng.standard_normal((m, m + 1)) * 10**rng.uniform(-2.5, .5)
        nu[:, 0] += 1
        nu /= np.linalg.norm(nu, axis=1)[:, None]
        b = np.where(rng.random(m) < .5, 0, rng.exponential(1, m)) * rng.choice([0, .3, 1])
        top = max(top, size(nu, b, c, 30000))
    bad += top > .055
    print(f"{m} faces, 80 random polyhedra, largest simulated size {top:.4f}, bound .05")

# ---- Gompertz at the exponential law: interest a has correlation -1/sqrt(2) ----
n, reps = 1000, 12000
out = []
for _ in range(12):
    x = rng.standard_exponential((reps // 12, n))
    m = x.mean(1)

    def best(f):
        lo, hi = np.zeros(len(m)), np.full(len(m), .35)
        for _ in range(28):
            p, q = lo + .382 * (hi - lo), lo + .618 * (hi - lo)
            up = f(p) < f(q)
            lo, hi = np.where(up, p, lo), np.where(up, hi, q)
        return np.maximum(f((lo + hi) / 2), f(np.full(len(m), 1e-9)))

    H = lambda b: np.expm1(b[:, None] * x).mean(1) / b
    out.append(2 * n * (best(lambda b: -np.log(H(b)) + b * m - 1) - best(lambda b: b * m - H(b))))
check(f"Gompertz a at the exponential law, n={n}", np.mean(np.concatenate(out) > C95), at_edge(2**-.5, C95), .007)
sys.exit(int(bad > 0))
