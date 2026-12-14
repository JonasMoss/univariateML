"""Nonstandard beta. Python 3 + NumPy/SciPy, one thread.

Exercise the joint MLE parametric bootstrap, refitting *both* endpoints
and shapes. Optimization uses log gaps in sample-range units. Repeated starts
and stationarity checks give no global guarantee. See 2026-12-14-twobeta-fit.md.
"""
import os
for key in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[key] = "1"

import numpy as np
from scipy.optimize import minimize
from scipy.special import betaln, digamma

SEED = 20261214
L, U = 1.1, 6.
BOUNDS = [(-45., 10.)]*2 + [(L, U)]*2
B = 39
REPS = 128
LEVEL = .95


def rate(n, p):
    z = (p - 2)*np.log(n)/p
    g = np.ones(2)
    np.divide(-np.expm1(-z), z, where=z != 0.)
    return np.sqrt(n * (p.sum()-1)*p[::-1]*np.log(n)*g/p)


def fit(x, start):
    n = x.size
    lo, hi = x.min(), x.max()
    width = hi-lo
    y = np.array([x-lo, hi-x])/width

    def objective(t):
        gaps, p = np.exp(t[:2]), t[2:]
        w = 1 + gaps.sum()
        dist = y + gaps[:, None]
        terms = np.log(dist).mean(axis=1)
        d = p.sum()-1
        ell = (p-1) @ terms - betaln(*p) - d*np.log(w)
        a = gaps*((p-1)*(1/dist).mean(axis=1)-d/w)
        b = terms-np.log(w)-digamma(p)+digamma(p.sum())
        return -ell, -np.r_[a, b]

    init = np.r_[-np.log(n)/np.asarray(start), start]
    res = minimize(objective, init, jac=True, method='L-BFGS-B',
                   bounds=BOUNDS, options=dict(ftol=1e-15, gtol=1e-10,
                                               maxls=50, maxiter=250))
    u, v, p, q = res.x
    assert min(u, v) > -44 and max(u, v) < 9
    t = res.x[2:]
    residual = np.linalg.norm(res.x - np.clip(res.x-res.jac, *zip(*BOUNDS)), np.inf)
    assert residual < 1e-5, (res, residual)
    return np.array([lo-width*np.exp(u), hi+width*np.exp(v)]), t, -res.fun, residual


def replicate(x, twice=False):
    n = x.size
    best = fit(x, (2., 2.))
    discrepancy = 0.
    if twice:
        other = fit(x, (1.35, 3.5))
        discrepancy = n*abs(best[2]-other[2])
        # Use the same deterministic first start in observation and resamples.
    endpoints, phat, ell, residual = best
    errors = (endpoints - [0., 1.])/np.diff(endpoints)[0]
    stat = np.abs(errors*rate(n, phat)).max()
    # Profile LR for both specified endpoints. Restore the change of units
    # in the full fit before comparing the two maximized likelihoods.
    means = np.array([np.log(x).mean(), np.log1p(-x).mean()])

    def restricted(q):
        return (betaln(*q)-(q-1)@means, digamma(q)-digamma(q.sum())-means)

    null = minimize(restricted, phat, method="L-BFGS-B", jac=True,
                    bounds=BOUNDS[2:], options=dict(gtol=1e-10, ftol=1e-15))
    err = np.linalg.norm(null.x-np.clip(null.x-null.jac, L, U), np.inf)
    lr = 2*n*(ell-np.log(np.ptp(x))+null.fun)
    assert lr >= -1e-6 and err < 1e-5, (null, lr)
    return np.array([stat, lr]), phat, max(residual, err), discrepancy


def experiment(n, p, rng):
    hits = np.zeros(2, dtype=int)
    diffs = []
    peak = 0.
    clipped = 0
    for i in range(REPS):
        x = rng.beta(*p, size=n)
        obs, phat, resid, gap = replicate(x, True)
        diffs.append(gap)
        peak = max(peak, resid)
        clipped += int(np.any((phat == L) | (phat == U)))
        boot = []
        for j in range(B):
            # Equivariance removes fitted location and scale in each draw.
            trial = rng.beta(*phat, size=n)
            stat, _, resid, _ = replicate(trial)
            peak = max(peak, resid)
            boot.append(stat)
        hits += obs <= np.sort(boot, axis=0)[int(LEVEL*(B+1))-1]
    print(n, np.round(p, 4), hits, clipped, '%.3g'%peak,
          '%.3g'%max(diffs), sum(d > 1e-5 for d in diffs), flush=True)


if __name__ == '__main__':
    print('n shapes [rectangle LR] at_bound max_residual max_start_gap n_gap_gt_1e-5')
    rng = np.random.default_rng(SEED)
    for n in (256, 2048):
        for pair in [(1.5, 2+1/np.log(n)), (2-1/np.log(n), 2+2/np.log(n)),
                     (1.4, 1.6), (2.5, 3.)]:
            experiment(n, np.array(pair), rng)
