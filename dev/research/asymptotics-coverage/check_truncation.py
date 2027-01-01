"""Numerical checks for truncation.md. Needs numpy, scipy and mpmath; about a minute.

Every line compares a simulated or quadrature value with the stated limit.
Exits with an error if one is outside its tolerance.
"""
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


corner = lambda c: .5 * chi2.sf(c, 1) + .25 * chi2.sf(c, 2)
check("half-line face, largest P(D > 3.84) over distances",
      max(truth_gap(d, C95) for d in np.linspace(0, 8, 1601)), .05, 1e-9)
print("cutoffs by distance:", [(d, round(brentq(lambda c: truth_gap(d, c) - .05, .5, 6), 2))
                               for d in (0, .5, 1, 1.5, 2)])
z = rng.standard_normal((400000, 2))
check("uniform corner, ray along the face", ray_gap(0, 0, C95, z), corner(C95), .0015)
grid = {(p, t): ray_gap(p, t, C95, z) for p in np.linspace(0, np.pi / 2, 10)
        for t in (0, .25, .5, 1, 1.5, 2, 3, 5)}
worst = max(grid, key=grid.get)
print("worst ray (angle, distance):", tuple(map(float, np.round(worst, 3))))
check("uniform corner, worst ray", grid[worst], corner(C95), .0015)
print("cutoff giving 95 percent at the corner:", round(brentq(lambda c: corner(c) - .05, 3, 6), 3))

# ---- the corner is the worst case (Proposition 5) ----
def slice_prob(a, phi, c):
    """M(a): P(D > c) given the position a along the ray."""
    q, s, k = np.sqrt(c), np.sin(phi), np.cos(phi)
    if a < 0:
        b = -a
        near = norm.sf(np.sqrt(c - b * b)) if b <= q * k else norm.sf((q - b * k) / s)
        return near + norm.sf((q + b * k) / s)
    # w^2 - (wk - as)_+^2 > c holds exactly for w above one root
    f = lambda w: w * w - max(w * k - a * s, 0)**2 - c
    w = brentq(f, 0, (q + a + 1) / s + q)
    return norm.sf(q) + norm.sf(w)


node, wt = np.polynomial.legendre.leggauss(60)


def exact_gap(phi, t, c):
    q = np.sqrt(c)
    cuts = np.unique(np.clip([t - 9, -q / np.cos(phi), -q * np.cos(phi), 0, q / np.tan(phi), t, t + 9], t - 9, t + 9))
    return sum((h - l) / 2 * sum(w * norm.pdf(x - t) * slice_prob(x, phi, c)
                                 for x, w in zip((h + l) / 2 + (h - l) / 2 * node, wt))
               for l, h in zip(cuts, cuts[1:]) if h > l)


for p, t in ((.1, .5), (.7, 0), (.7, 1.5), (1.3, .5)):
    check(f"slice formula against simulation, angle {p}, distance {t}", ray_gap(p, t, C95, z), exact_gap(p, t, C95), .0015)
for c in (2.7, C95, 6.63):
    top = max(exact_gap(p, t, c) for p in (.02, .1, .3, .6, .9, 1.2, 1.5) for t in (0, .1, .3, 1, 3))
    print(f"c={c:.2f}: largest on the grid {top:.5f}, corner {corner(c):.5f}")
    bad += top > corner(c)

# Certificate for Lemma 6 on [1/2, pi/2] at gamma = 1.35, in interval arithmetic.
iv = mp.iv
iv.dps = 20
N = 400
half = iv.pi / 2
pts = [iv.mpf(i) / N * half for i in range(N + 1)]
gam = iv.mpf('1.35')
inc = lambda x: iv.exp(-gam * (1 / iv.sin(x)**2 - 1))      # increasing in x
area, largest = iv.mpf(0), -10.
for x, y in zip(pts, pts[1:]):
    top_y = iv.mpf(1) if y is pts[-1] else inc(y)
    area += (y - x) * top_y                                 # upper sum
    if y.b >= .5:
        edge = iv.mpf(1) if y is pts[-1] else iv.exp(-gam * (1 / iv.sin(y) - 1))
        largest = max(largest, float((2 * area + (half - x) * edge - x).b))
print(f"certified upper bound for Lemma 6 on [1/2, pi/2]: {largest:.4f} (must be negative)")
bad += not largest < 0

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
check("uniform truth, P(finite MLE)", fin.mean(), .5, .03)
muhat = -th[fin, 0] / (2 * th[fin, 1])
scale = 2 / (2 * np.sqrt(15))
check("uniform truth, upper quartile of the fitted mean (Cauchy)", np.quantile(muhat, .75), scale, .02)
check("uniform truth, 95th percentile of the fitted mean (Cauchy)", np.quantile(muhat, .95), scale * np.tan(.45 * np.pi), .15)
for mu in (0., .5, 50.):
    # ray theta2 = -s, theta1 = 2 mu s, s >= 0
    t, l0 = tilt((2 * mu * T[:, :1] - T[:, 1:]), (2 * mu * node - node**2)[None])
    l0 = np.where(t[:, 0] > 0, l0, 0)
    got = np.mean(2 * n * (lmax - l0) > C95)
    phi = np.arctan2(np.sqrt(4 / 45), 2 * mu * np.sqrt(1 / 3))  # information metric
    check(f"uniform truth, P(D(mean={mu:g}) > 3.84), n={n}", got, ray_gap(phi, 0, C95, z), .006)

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
