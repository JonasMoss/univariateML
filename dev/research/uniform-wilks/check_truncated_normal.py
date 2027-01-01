"""Numerical checks for truncated-normal.md. Needs numpy, scipy and mpmath; under a minute."""
import sys

import mpmath as mp
import numpy as np
from scipy.optimize import brentq
from scipy.special import log_ndtr
from scipy.stats import chi2, norm

rng = np.random.default_rng(20270101)
C95 = chi2.ppf(.95, 1)
bad = 0


def check(label, got, want, tol):
    global bad
    ok = abs(got - want) <= tol
    bad += not ok
    print(f"{'ok ' if ok else 'BAD'} {label}: {got:.4f}, limit {want:.4f}")


# ---- limit geometry ----
def truth_gap(d, c):
    """Limit P(D > c) when the truth is d standard units from the face."""
    # Z ~ N(0, 1) is the score error and the estimate is min(Z - d, 0).
    # D = Z^2 if Z <= d, else 2 d Z - d^2.
    r = np.sqrt(c)
    low = norm.cdf(-r) + max(0., norm.cdf(d) - norm.cdf(r))
    return low + (norm.sf(max(d, (c + d * d) / (2 * d))) if d > 0 else 0.)


def ray_gap(phi, t, c, z):
    """P(D > c) for a ray at angle phi in the half-plane y >= 0, truth t along it."""
    r = np.array([np.cos(phi), np.sin(phi)])
    g = z + t * r
    along = np.maximum(g @ r, 0)
    null = ((g - along[:, None] * r)**2).sum(1)
    return np.mean(null - np.minimum(g[:, 1], 0)**2 > c)


check("half-line, largest P(D > 3.84) over distances",
      max(truth_gap(d, C95) for d in np.linspace(0, 8, 1601)), .05, 1e-9)
print("cutoffs by distance:", [(d, round(brentq(lambda c: truth_gap(d, c) - .05, .5, 6), 2))
                               for d in (0, .5, 1, 1.5, 2)])
z = rng.standard_normal((400000, 2))

# ---- half-line [0, Inf): the likelihood is a function of R = mean(x^2)/mean(x)^2 ----
mp.mp.dps = 40
deltas = np.concatenate([-np.geomspace(3000, 5, 900), np.linspace(-4.99, 12, 1800)])
ratio, mean1 = [], []
for d in deltas:
    d = mp.mpf(float(d))
    lam = mp.npdf(d) / mp.ncdf(d)
    ratio.append(float((1 + d * (d + lam)) / (d + lam)**2))
    mean1.append(float(d + lam))
ratio, mean1 = np.array(ratio), np.array(mean1)


def loglik(mu, s, R):           # sample mean 1, s = 1/sd^2, one observation
    return (-(R - 2 * mu + mu * mu) * s / 2 + np.log(s) / 2
            - log_ndtr(mu * np.sqrt(s)) - np.log(2 * np.pi) / 2)


def best(R):
    d = np.interp(R, ratio[::-1], deltas[::-1])
    sd = 1 / np.interp(d, deltas, mean1)
    return np.where(R >= ratio[0], -1., loglik(d * sd, sd**-2, R)), np.where(R >= 2, np.inf, sd)


def profile(mu, R):
    lo, hi = np.full(R.shape, -40.), np.full(R.shape, 20.)
    for _ in range(60):
        m = (lo + hi) / 2
        s = np.exp(m)
        w = mu * np.sqrt(s)
        haz = np.exp(-w * w / 2 - np.log(2 * np.pi) / 2 - log_ndtr(w))
        up = -(R - 2 * mu + mu * mu) + 1 / s - haz * mu / np.sqrt(s) > 0
        lo, hi = np.where(up, m, lo), np.where(up, hi, m)
    return loglik(mu, np.exp((lo + hi) / 2), R)


def half_line(delta, n, reps):
    """Sample means and second moments with sd 1 (delta = -inf: unit exponential)."""
    a, b = [], []
    for _ in range(max(1, reps * n // 4000000)):
        k = reps // max(1, reps * n // 4000000)
        u = rng.random((k, n))
        x = -np.log(u) if delta == -np.inf else None
        if x is None:           # upper tail from -delta, by inversion on the log scale
            from scipy.special import ndtri_exp
            x = -ndtri_exp(np.log(u) + log_ndtr(delta)) + delta
        a.append(x.mean(1)), b.append((x * x).mean(1))
    return np.concatenate(a), np.concatenate(b)


n = 20000
m, q = half_line(-np.inf, n, 4000)
_, sd = best(q / m**2)
fin = np.isfinite(sd)
check("exponential truth, P(finite MLE)", fin.mean(), .5, .03)
# sd^2 is near sqrt(n)/(lambda^2 |Z|): compare the median of sqrt(n)/sd^2 with that of |Z|
check("exponential truth, median sqrt(n)/sd^2", np.median(np.sqrt(n) / (sd[fin] * m[fin])**2), norm.ppf(.75), .05)

print("Wilks coverage for the mean, window [0, Inf), 20000 samples each")
for n in (50, 200, 1000):
    row = []
    for d in (-100, -20, -8, -4, -2, 0, 2, 4, 8):
        m, q = half_line(d, n, 20000)
        R = q / m**2
        row.append(np.mean(2 * n * (best(R)[0] - profile(d / m, R)) <= C95))
    print(f"  n={n}:", np.round(row, 3))
    if n == 1000:
        check("smallest coverage at n=1000 (lower bound .95)", min(row), .95, .006)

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
for mu in (0., .5, 50.):
    # ray theta2 = -s, theta1 = 2 mu s, s >= 0
    t, l0 = tilt((2 * mu * T[:, :1] - T[:, 1:]), (2 * mu * node - node**2)[None])
    l0 = np.where(t[:, 0] > 0, l0, 0)
    got = np.mean(2 * n * (lmax - l0) > C95)
    phi = np.arctan2(np.sqrt(4 / 45), 2 * mu * np.sqrt(1 / 3))  # information metric
    check(f"uniform truth, P(D(mean={mu:g}) > 3.84), n={n}", got, ray_gap(phi, 0, C95, z), .006)

sys.exit(int(bad > 0))
