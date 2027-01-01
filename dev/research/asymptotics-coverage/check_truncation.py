"""Numerical checks for truncation.md. Needs numpy and scipy; under a minute.

Every line compares a simulated or quadrature value with the stated limit.
Exits with an error if one is outside its tolerance.
"""
import sys

import numpy as np
from scipy.stats import norm

rng = np.random.default_rng(20270101)
bad = 0


def check(label, got, want, tol):
    global bad
    ok = abs(got - want) <= tol
    bad += not ok
    print(f"{'ok ' if ok else 'BAD'} {label}: {got:.4f}, limit {want:.4f}")


# ---- exponential truth on [0, Inf): score for the quadratic tilt, standardized ----
n, reps = 20000, 4000
m, q = np.array([(x.mean(), (x * x).mean()) for x in (rng.standard_exponential(n) for _ in range(reps))]).T
R = q / m**2            # a finite MLE exists exactly when R < 2
check("exponential truth, P(finite MLE)", np.mean(R < 2), .5, .03)
# at the edge 2 - R is the efficient score: theta2 = -(2 - R) / 4 to first order, theta1 = -1
sd2 = 2 / (2 - R[R < 2])
check("exponential truth, median sqrt(n)/sd^2", np.median(np.sqrt(n) / sd2), norm.ppf(.75), .05)

# ---- bounded window [-1, 1], uniform truth ----
node, wt = np.polynomial.legendre.leggauss(40)


def tilt(T, B, start=None):
    """Maximize theta*T - log mean exp(theta*B) by damped Newton; B is (k, nodes)."""
    th = np.zeros(T.shape)
    for _ in range(40):
        e = th @ B
        top = e.max(1, keepdims=True)
        p = wt * np.exp(e - top)
        Z = p.sum(1, keepdims=True)
        p /= Z
        mu = p @ B.T
        V = np.einsum('ri,ai,bi->rab', p, B, B) - mu[:, :, None] * mu[:, None, :]
        step = np.linalg.solve(V, (T - mu)[:, :, None])[:, :, 0]
        th += step * np.minimum(1, 2 / np.maximum(np.abs(step).max(1, keepdims=True), 1e-300))
    e = th @ B
    top = e.max(1)
    return th, (th * T).sum(1) - top - np.log((wt * np.exp(e - top[:, None])).sum(1) / 2)


n, reps = 400, 40000
x = rng.uniform(-1, 1, (reps, n))
T = np.stack([x.mean(1), (x * x).mean(1)], 1)
th, l2 = tilt(T, np.stack([node, node**2]))
_, l1 = tilt(T[:, :1], node[None])
fin = th[:, 1] < 0
lmax = np.where(fin, l2, l1)
check("uniform truth, P(finite MLE)", fin.mean(), .5, .03)
muhat = -th[fin, 0] / (2 * th[fin, 1])
scale = 2 / (2 * np.sqrt(15))
check("uniform truth, upper quartile of the fitted mean (Cauchy)", np.quantile(muhat, .75), scale, .02)
check("uniform truth, 95th percentile of the fitted mean (Cauchy)", np.quantile(muhat, .95), scale * np.tan(.45 * np.pi), .15)
# ---- estimated bounds ----
n, reps = 2000, 20000
p0 = np.array([.8, -1.])        # interior truth on [-1, 1]
g = np.linspace(-1, 1, 20001)
f = np.exp(p0[0] * g + p0[1] * g * g)
F = np.concatenate([[0], np.cumsum((f[1:] + f[:-1]) / 2)])
fa, fb = f[0] / (F[-1] * 1e-4), f[-1] / (F[-1] * 1e-4)
F /= F[-1]
E, known, lo, hi = [], [], [], []
B = np.stack([node, node**2])
for _ in range(10):
    x = np.interp(rng.random((reps // 10, n)), F, g)
    T = np.stack([x.mean(1), (x * x).mean(1)], 1)
    known.append(tilt(T, B)[0])
    a, b = x.min(1), x.max(1)
    c, h = (a + b) / 2, (b - a) / 2
    y = (x - c[:, None]) / h[:, None]
    t, _ = tilt(np.stack([y.mean(1), (y * y).mean(1)], 1), B)
    t2 = t[:, 1] / h**2
    E.append(np.stack([t[:, 0] / h - 2 * c * t2, t2], 1))
    lo.append(n * (a + 1)), hi.append(n * (1 - b))
E, known, lo, hi = map(np.concatenate, (E, known, lo, hi))
check("estimated bounds, mean of n(min - a) f(a)", lo.mean() * fa, 1, .03)
check("estimated bounds, mean of n(b - max) f(b)", hi.mean() * fb, 1, .03)
check("estimated bounds, sd ratio to known bounds, quadratic tilt", E[:, 1].std() / known[:, 1].std(), 1, .03)
check("estimated bounds, correlation of min with the tilt", np.corrcoef(lo, E[:, 1])[0, 1], 0, .05)
sys.exit(int(bad > 0))
