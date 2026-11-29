"""Resolution (rounded-data) likelihood under float64 / float32 / decimal grids.

Each stored value y stands for the cell of reals that round to it.
Float cells: [y - (y - prev(y))/2, y + (next(y) - y)/2], width = (next - prev)/2.
Decimal cells: [y - d/2, y + d/2]. Ties are grouped with counts.

Part A: 2-component normal mixture on single-normal data (n = 200).
  regular  = best fit with both sigma_j >= 0.05 (exact cell probabilities)
  spike    = component 1 shrinks inside one cell and captures all of its
             weight w (sigma_1 -> 0 limit); w, mu_2, sigma_2 optimised.
Part B: 3-parameter Weibull (n = 200).
  regular  = local ML with c >= 1 (cells are far narrower than the fit's scale)
  boundary = loc at the lower edge of x_(1)'s cell, c <= 1, exact cell
             probability for x_(1); compared with Smith's estimator.
"""
import json, sys
import numpy as np
from scipy.optimize import minimize
from scipy.special import log_ndtr, logsumexp, gamma as G
from multiprocessing import Pool

N = 200
GRIDS = ["f8", "f4", 1e-3, 1e-2, 1e-1]

def make_cells(x, grid):
    if grid in ("f8", "f4"):
        T = np.float64 if grid == "f8" else np.float32
        y = x.astype(T)
        lo = np.nextafter(y, T(-np.inf)).astype(np.float64)
        hi = np.nextafter(y, T(np.inf)).astype(np.float64)
        y = y.astype(np.float64)
        hw = (hi - lo) / 4.0          # half of width (next - prev)/2
    else:
        y = np.round(x / grid) * grid
        hw = np.full_like(y, grid / 2)
    u, idx, m = np.unique(y, return_index=True, return_counts=True)
    return u, hw[idx], m.astype(float)

def logp_norm(u, hw, mu, s):
    out = np.empty_like(u)
    fine = (2 * hw / s) < 1e-5
    out[fine] = -0.5 * ((u[fine] - mu) / s) ** 2 - np.log(s) - 0.5 * np.log(2 * np.pi) + np.log(2 * hw[fine])
    if (~fine).any():
        a = (u[~fine] - hw[~fine] - mu) / s; b = (u[~fine] + hw[~fine] - mu) / s
        pos = a > 0
        lb = np.where(pos, log_ndtr(-a), log_ndtr(b))
        la = np.where(pos, log_ndtr(-b), log_ndtr(a))
        with np.errstate(divide="ignore"):
            out[~fine] = lb + np.log1p(-np.exp(la - lb))
    return out

FLOOR = 0.05

def reg_obj(p, u, hw, m):
    a, m1, ls1, m2, ls2 = p
    s1, s2 = np.exp(ls1), np.exp(ls2)
    if s1 < FLOOR or s2 < FLOOR or abs(a) > 30: return 1e300
    lw, l1w = -np.logaddexp(0, -a), -np.logaddexp(0, a)
    v = np.sum(m * np.logaddexp(lw + logp_norm(u, hw, m1, s1), l1w + logp_norm(u, hw, m2, s2)))
    return -v if np.isfinite(v) else 1e300

def fit_regular(u, hw, m, rng):
    x = np.repeat(u, m.astype(int)); best = None
    starts = []
    for q in (0.15, 0.5, 0.85):
        cut = np.quantile(x, q); L, R = x[x <= cut], x[x > cut]
        starts.append([np.log(len(L) / len(R)), L.mean(), np.log(max(L.std(), .2)), R.mean(), np.log(max(R.std(), .2))])
    for _ in range(4):
        starts.append([rng.normal(), rng.choice(x), np.log(rng.uniform(.2, 1.2)), rng.choice(x), np.log(rng.uniform(.5, 1.5))])
    for s in starts:
        r = minimize(reg_obj, s, args=(u, hw, m), method="Nelder-Mead", options=dict(maxfev=3000, xatol=1e-9, fatol=1e-10))
        if best is None or r.fun < best.fun: best = r
    return -best.fun, best.x

def spike_value(j, u, hw, m):
    Ntot = m.sum(); mask = np.arange(len(u)) != j
    xs = np.repeat(u[mask], m[mask].astype(int))
    def f(q):
        lw, m2, ls2 = q
        if np.exp(ls2) < FLOOR or lw > 0: return 1e300
        lp = logp_norm(u, hw, m2, np.exp(ls2)); l1w = np.log1p(-np.exp(lw))
        v = m[j] * np.logaddexp(lw, l1w + lp[j]) + np.sum(m[mask] * (l1w + lp[mask]))
        return -v if np.isfinite(v) else 1e300
    r = minimize(f, [np.log(m[j] / Ntot), xs.mean(), np.log(xs.std())], method="Nelder-Mead",
                 options=dict(maxfev=2000, xatol=1e-10, fatol=1e-11))
    return -r.fun, np.exp(r.x[0])

def part_a(args):
    grid, shift, rep = args
    rng = np.random.default_rng([rep, 7 if shift else 3])
    x = rng.standard_normal(N) + shift
    u, hw, m = make_cells(x, grid)
    reg, p = fit_regular(u, hw, m, rng)
    mu0, s0 = np.average(u, weights=m), np.sqrt(np.cov(u, aweights=m))
    lp0 = logp_norm(u, hw, mu0, s0)
    score = m * np.log(m / m.sum()) - m * lp0           # approximate spike gain per cell
    cand = np.argsort(-score)[:8]
    vals = [(spike_value(j, u, hw, m), j) for j in cand]
    (sp, w), j = max(vals, key=lambda t: t[0][0])
    z = np.abs(u - mu0)
    return dict(grid=str(grid), shift=shift, rep=rep, regular=reg, spike=sp, w=w, x_spike=u[j], m_spike=m[j],
                width_spike=2 * hw[j], finest=bool(hw[j] <= hw.min() * (1 + 1e-12)),
                extreme=bool(j == np.argmax(z)), reg_min_sigma=float(np.exp(min(p[2], p[4]))), n_cells=len(u))

# ---------- Weibull ----------
def wlogf(x, loc, c, lam):
    y = (x - loc) / lam
    return np.log(c / lam) + (c - 1) * np.log(y) - y ** c

def part_b(args):
    grid, c_true, L, rep = args
    rng = np.random.default_rng([rep, int(c_true * 10), int(L), 11])
    x = rng.weibull(c_true, N) + L
    u, hw, m = make_cells(x, grid)
    assert m.max() == 1
    lw_sum = np.sum(np.log(2 * hw))
    sd, rg = u.std(), u[-1] - u[0]
    # regular: local ML, c >= 1
    def fr(p):
        t, a, b = p
        if a < 0: return 1e300
        with np.errstate(all="ignore"):
            v = wlogf(u, u[0] - np.exp(t), np.exp(a), np.exp(b)).sum()
        return -v if np.isfinite(v) else 1e300
    best = None
    for g in (0.01, 0.1, 0.5):
        for c0 in (1.2, 2.0, 3.5):
            gap = g * sd; lam0 = (u.mean() - u[0] + gap) / G(1 + 1 / c0)
            r = minimize(fr, [np.log(gap), np.log(c0), np.log(lam0)], method="Nelder-Mead", options=dict(maxfev=4000, xatol=1e-10, fatol=1e-12))
            if best is None or r.fun < best.fun: best = r
    reg = -best.fun + lw_sum; c_reg = np.exp(best.x[1])
    # boundary: loc = lower edge of x_(1)'s cell, c <= 1
    loc = u[0] - hw[0]; w1 = 2 * hw[0]; y = u[1:] - loc
    def fb(q, smith=False):
        a, b = q
        if a > 0: return 1e300
        c, lam = np.exp(a), np.exp(b)
        with np.errstate(all="ignore"):
            rest = wlogf(u[1:], u[0] if smith else loc, c, lam).sum()
            first = 0.0 if smith else np.log(-np.expm1(-(w1 / lam) ** c))
        v = rest + first
        return -v if np.isfinite(v) else 1e300
    out = {}
    for smith in (False, True):
        bb = None
        for c0 in (0.05, 0.3, 0.7, 0.99):
            r = minimize(fb, [np.log(c0), np.log(y.mean())], args=(smith,), method="Nelder-Mead",
                         options=dict(maxfev=4000, xatol=1e-10, fatol=1e-12))
            if bb is None or r.fun < bb.fun: bb = r
        out[smith] = (-bb.fun, np.exp(bb.x[0]))
    bnd = out[False][0] + np.sum(np.log(2 * hw[1:]))
    return dict(grid=str(grid), c_true=c_true, L=L, rep=rep, regular=reg, c_reg=c_reg, boundary=bnd,
                c_bnd=out[False][1], c_smith=out[True][1], x1=u[0], w1=w1)

if __name__ == "__main__":
    reps = int(sys.argv[1])
    ja = [(g, s, r) for g in GRIDS for s in (0.0, 10.0) for r in range(reps)]
    jb = [(g, c, L, r) for g in ("f8", "f4") for c in (0.5, 1.5) for L in (0.0, 10.0) for r in range(reps)]
    with Pool(4) as pool:
        A = pool.map(part_a, ja, chunksize=2)
        B = pool.map(part_b, jb, chunksize=2)
    json.dump(dict(A=A, B=B), open(sys.argv[2], "w"), default=float)
