"""Numerical checks for wilks.md. Needs numpy and scipy; under a minute."""
import sys

import numpy as np
from scipy.optimize import brentq
from scipy.stats import chi2

rng = np.random.default_rng(1)
node, wt = np.polynomial.legendre.leggauss(80)
C95 = chi2.ppf(.95, 1)


def quad(f, a, b):
    return 0. if b <= a else (b - a) / 2 * np.sum(wt * f((a + b) / 2 + (b - a) / 2 * node))


def at_edge(rho, c):
    """P(D > c) at an edge truth, for correlation rho: P(phi, 0) with cos(phi) = |rho|."""
    p, g = np.arccos(abs(rho)), c / 2
    if p == 0:
        return .5 * chi2.sf(c, 1) + .25 * chi2.sf(c, 2)
    F = (2 * quad(lambda x: np.exp(-g / np.tan(x)**2), 0, p)
         + quad(lambda x: np.exp(-g * (1 / (np.sin(p) * np.sin(x)) - 1)), p, np.pi / 2) - p)
    return .5 * chi2.sf(c, 1) + .25 * np.exp(-g) + F * np.exp(-g) / (2 * np.pi)


def cutoff(rho, alpha=.05):
    return brentq(lambda c: max(at_edge(rho, c), chi2.sf(c, 1)) - alpha, 1, 12)


print("|rho|  size of 3.84  cutoff 90 / 95 / 99")
for r in (0, .25, .5, .7071, .8, .9, .95, .99, .999, 1):
    print(f"{r:<6} {max(at_edge(r, C95), .05):.4f}       ", *(round(cutoff(r, a), 2) for a in (.1, .05, .01)))

bad = 0
# A half-space in five dimensions depends on the correlation only.
z = rng.standard_normal((400000, 5))
nu, w = rng.standard_normal((2, 5))
nu /= np.linalg.norm(nu)
w = .95 * nu + np.sqrt(1 - .95**2) * (w - w @ nu * nu) / np.linalg.norm(w - w @ nu * nu)
free = np.maximum(-(z @ nu), 0)**2                     # C = {h: nu.h >= 0}
on = z - (z @ w)[:, None] * w
nl = nu - nu @ w * w
null = (z @ w)**2 + np.maximum(-(on @ nl), 0)**2 / (nl @ nl)
got, want = np.mean(null - free > C95), at_edge(.95, C95)
print(f"five dimensions, rho=.95: {got:.4f}, formula {want:.4f}")
bad += abs(got - want) > .0015

# Gompertz at the exponential law: interest a has correlation -1/sqrt(2), interest b is the edge coordinate.
n, reps = 1000, 24000
Da, out = [], 0
for _ in range(24):
    x = rng.standard_exponential((reps // 24, n))
    m = x.mean(1)

    def best(f):
        lo, hi = np.zeros(len(m)), np.full(len(m), .35)
        for _ in range(28):
            p, q = lo + .382 * (hi - lo), lo + .618 * (hi - lo)
            up = f(p) < f(q)
            lo, hi = np.where(up, p, lo), np.where(up, hi, q)
        return np.maximum(f((lo + hi) / 2), f(np.full(len(m), 1e-9)))

    H = lambda b: (np.expm1(b[:, None] * x).mean(1)) / b
    free = best(lambda b: -np.log(H(b)) + b * m - 1)
    null = best(lambda b: b * m - H(b))
    Da.append(2 * n * (free - null))
Da = np.concatenate(Da)
got, want = np.mean(Da > C95), at_edge(2**-.5, C95)
print(f"Gompertz a at the exponential law, n={n}: {got:.4f}, limit {want:.4f}")
bad += abs(got - want) > .006

# Two faces: the null is the apex of a wide wedge, which is worse than any single face.
g = rng.standard_normal((400000, 2))
print("wedge near a half-plane, null = apex:", np.mean(g[:, 0]**2 + np.maximum(g[:, 1], 0)**2 > C95),
      "limit", .5 * chi2.sf(C95, 1) + .5 * chi2.sf(C95, 2))
sys.exit(int(bad > 0))
