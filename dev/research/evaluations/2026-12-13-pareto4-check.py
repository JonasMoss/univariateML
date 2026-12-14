"""Shifted Pareto truth, Pareto IV fits. Requires NumPy and SciPy.

Use log excesses Y, true log scale zero and true rate lambda0=1.
Pair finite exponential spacings and their Poisson limits. Optimize the
rate exactly, and solve the endpoint score locally at each grid width.
The grids can miss wins. The finite Newton checks do not exclude other
stationary points, and the limiting Poisson series has a finite cutoff.
"""
import os

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.special import expit

SEED, REPS = 20261213, 2048
SIZES = (1024, 16384)
WIDTHS = np.geomspace(1, 12, 25)


def profile(u, t, x, n=None, b=None, optimize=True):
    # x=d/t. At held scale d=0 relative to truth and u includes first depth.
    v = u/t
    for _ in range(20):
        z = x[:, None]-v
        p = expit(z)
        total = p.sum(axis=1)
        curvature = (p*(1-p)).sum(axis=1)
        if n is None:
            score = t-total
        else:
            loss = np.logaddexp(0, z).sum(axis=1)
            shift = t*(loss/n-x)
            rate = n/(b+shift)
            w = t*rate*(1-total/n)
            score = w-total
            curvature = (1+t*rate/n)*curvature-w*w/n
        if not optimize or np.max(abs(score)) < 1e-10:
            break
        assert np.min(curvature) > 0
        x = x+np.clip(score/curvature, -2, 2)
    else:
        raise ArithmeticError("endpoint Newton iteration did not converge")
    if optimize:
        assert np.min(curvature) > 0
    assert x.max() < 10
    if n is None:
        gain = t*x-np.logaddexp(0, z).sum(axis=1)
        return gain, t*x
    gain = -n*np.log1p(shift/b)-loss
    # Independent evaluation using the original density on log excesses.
    # sum(log(1+exp(-z))) = (b-t*x)*n/t + loss.
    direct = n*np.log(rate)-rate*(b-t*x)-(1+rate*t/n)*loss
    hard = n*(np.log(n/b)-1)
    np.testing.assert_allclose(gain, direct-hard, atol=2e-10, rtol=1e-11)
    return gain, t*x, -rate*(n/b)*shift


def full_sample_check(gaps, b, t, result):
    # One draw per batch, all ranks. Direct Pareto IV likelihood on the
    # log excesses relative to the fitted hard endpoint. Long double
    # reduces cancellation in z-(alpha+1)*log(1+exp(z)).
    n = len(gaps)
    y = np.cumsum(gaps.astype(np.longdouble)/(n-np.arange(n)))
    gain, d, correction = (v[0] for v in result)
    gamma = np.longdouble(n)/t
    z = gamma*(y-d/np.longdouble(n))
    soft = np.logaddexp(0, z)
    alpha = n/soft.sum()
    rate = alpha*gamma
    hard = n/y.sum()
    contrast = n*np.log(rate/hard)+(z-(alpha+1)*soft).sum()+n
    assert abs(n*(rate-hard)-correction) < 1e-8
    assert abs(contrast-gain) < 1e-7
    assert abs(y.sum()-b) < 1e-8


def experiment(rng, rows):
    # First mark is Exp(1). Later marks are cumulative Exp(1) spacings.
    gaps = rng.exponential(size=(rows, max(SIZES)))
    first = gaps[:, 0].copy()
    gaps[:, 0] = 0
    marks = gaps[:, :1024].cumsum(axis=1)
    cuts = np.searchsorted(marks.min(axis=0), 48*WIDTHS)
    assert cuts.max() < marks.shape[1]
    # Dropping marks after this cutoff costs <= n exp(10-48) at checked
    # finite trials since finite spacings dominate Poisson spacings.
    base, held = [], []
    for t, k in zip(WIDTHS, cuts):
        u = marks[:, :k]
        base.append(profile(u, t, np.zeros(rows)))
        held.append(profile(u+first[:, None], t, np.zeros(rows), optimize=False)[0])
    limit, location = np.array(base).transpose(1, 2, 0)
    best = limit.max(axis=1)
    for n in SIZES:
        b = gaps[:, :n].sum(axis=1)
        finite = (gaps[:, :1024]*n/(n-np.arange(1024))).cumsum(axis=1)
        fits, fixed = [], []
        for i, (t, k) in enumerate(zip(WIDTHS, cuts)):
            u = finite[:, :k]
            fits.append(profile(u, t, location[:, i]/t, n, b))
            constrained = profile(u+first[:, None], t, np.zeros(rows),
                                  n, b+first, optimize=False)
            fixed.append(constrained[0])
            full_sample_check(gaps[0, :n], b[0], t, fits[-1])
            uncentered = gaps[0, :n].copy()
            uncentered[0] = first[0]
            full_sample_check(uncentered, b[0]+first[0], t, constrained)
        gain, d, correction = np.array(fits).transpose(1, 2, 0)
        assert np.max(fixed) < 0 and np.max(held) < 0
        j = np.arange(rows), gain.argmax(axis=1)
        yield np.column_stack((best > 0, limit[:, ::2].max(axis=1) > 0,
                               gain[j] > 0, gain[:, ::2].max(axis=1) > 0,
                               np.max(abs(gain-limit), axis=1),
                               abs(gain[j]-best), abs(d[j]-location[j]),
                               abs(correction[j]-location[j]),
                               np.max(abs(np.array(fixed)-held), axis=0)))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    data = np.concatenate([list(experiment(rng, 128)) for _ in range(REPS//128)], axis=1)
    print(f"seed {SEED}, {REPS} paired draws, 13/25 widths from 1 to 12")
    print("n limit13 limit25 finite13 finite25 mismatch25 "
          "median_max_gain_error median_peak_error median_d_error_wins "
          "median_rate_error_wins median_max_held_error")
    for n, rows in zip(SIZES, data):
        win, coarse, fit, small, err, peak, d, rate, held = rows.T
        hits = fit > 0
        print(n, int(coarse.sum()), int(win.sum()), int(small.sum()), int(fit.sum()),
              int((fit != win).sum()), *np.round([np.median(x) for x in
                  (err, peak, d[hits], rate[hits], held)], 6))
