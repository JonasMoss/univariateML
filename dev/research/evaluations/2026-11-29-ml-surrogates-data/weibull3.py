"""3-parameter Weibull: k=1 trimmed likelihood vs MPS vs ML.

True loc=0, scale=1. Parametrisation: loc = x_(1) - exp(t), c = exp(a), lam = exp(b).
Trimmed objective: drop the single largest log-density term. Its loc = x_(1)
boundary (finite only for c <= 1) is evaluated explicitly as a 2-parameter fit
of the remaining n-1 points with c <= 1. Escape to the smallest-extreme-value
(Gumbel) limit is flagged when c hits its upper bound.
"""
import json, sys, time
import numpy as np
from scipy.optimize import minimize
from scipy.special import gamma as G
from multiprocessing import Pool

A_LO, A_HI = np.log(0.05), np.log(50.0)

def logf(x, loc, c, lam):
    y = (x - loc) / lam
    return np.log(c / lam) + (c - 1) * np.log(y) - y**c

def obj(kind, p, x):
    t, a, b = p
    loc, c, lam = x[0] - np.exp(t), np.exp(a), np.exp(b)
    if kind == "mps":
        z = ((x - loc) / lam) ** c
        d = np.diff(z)
        s = np.log(-np.expm1(-z[0])) - z[-1] + np.sum(-z[:-1] + np.log(-np.expm1(-d)))
        return s
    lf = logf(x, loc, c, lam)
    if kind == "ml":
        return lf.sum()
    return np.sort(lf)[:-1].sum()          # trimmed, k = 1

def safe(f):
    def g(p):
        with np.errstate(all="ignore"):
            v = f(p)
        return -v if np.isfinite(v) else 1e300
    return g

def fit(kind, x):
    sd, rng_ = x.std(), x[-1] - x[0]
    bounds = [(-35, np.log(20 * (rng_ + sd))), (0.0 if kind == "ml" else A_LO, A_HI), (np.log(1e-3 * sd), np.log(100 * (rng_ + sd)))]
    f = safe(lambda p: obj(kind, p, x))
    best = None
    for g in (0.01, 0.1, 0.5):
        for c0 in ((1.2, 1.5, 3.0) if kind == 'ml' else (0.6, 1.5, 3.0)):
            gap = g * sd
            lam0 = max(x.mean() - (x[0] - gap), 1e-3 * sd) / G(1 + 1 / c0)
            p0 = np.clip([np.log(gap), np.log(c0), np.log(lam0)], [b[0] + 1e-9 for b in bounds], [b[1] - 1e-9 for b in bounds])
            r = minimize(f, p0, method="Powell", bounds=bounds, options=dict(maxfev=4000, xtol=1e-9, ftol=1e-12))
            r = minimize(f, r.x, method="Nelder-Mead", bounds=bounds, options=dict(maxfev=4000, xatol=1e-10, fatol=1e-12))
            if best is None or r.fun < best.fun:
                best = r
    t, a, b = best.x
    out = dict(val=-best.fun, loc=float(x[0] - np.exp(t)), c=float(np.exp(a)), lam=float(np.exp(b)),
               boundary=bool(t < -25), escape=bool(a > A_HI - 0.01))
    if kind == "trim":   # explicit loc = x_(1) boundary, c <= 1, drop x_(1)
        y = x[1:] - x[0]
        fb = safe(lambda q: logf(y, 0.0, np.exp(q[0]), np.exp(q[1])).sum())
        bb = None
        for c0 in (0.3, 0.7, 0.99):
            r = minimize(fb, [np.log(c0), np.log(y.mean())], method="Nelder-Mead",
                         bounds=[(A_LO, 0.0), (np.log(1e-4 * sd), np.log(100 * (rng_ + sd)))],
                         options=dict(maxfev=4000, xatol=1e-10, fatol=1e-12))
            if bb is None or r.fun < bb.fun:
                bb = r
        if -bb.fun >= out["val"] - 1e-9:
            out = dict(val=-bb.fun, loc=float(x[0]), c=float(np.exp(bb.x[0])), lam=float(np.exp(bb.x[1])),
                       boundary=True, escape=False)
    if kind == "ml":   # local MLE restricted to c >= 1 (global ML sup is +inf for every sample)
        out["diverged"] = False
        out["at_c1"] = bool(out["c"] < 1.0005)
    return out

def one(args):
    c, n, rep = args
    rng = np.random.default_rng([int(c * 1000), n, rep])
    x = np.sort(rng.weibull(c, n))
    return dict(c_true=c, n=n, rep=rep, x1=float(x[0]), **{k: fit(k, x) for k in ("trim", "mps", "ml")})

if __name__ == "__main__":
    reps = int(sys.argv[1]); out = sys.argv[2]
    jobs = [(c, n, r) for c in (0.5, 0.8, 1.5, 3.0) for n in (50, 200) for r in range(reps)]
    t0 = time.time()
    with Pool(4) as pool:
        res = pool.map(one, jobs, chunksize=4)
    json.dump(res, open(out, "w"))
    print(f"{len(res)} fits in {time.time() - t0:.0f}s")
