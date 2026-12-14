"""Power and Pareto truth in the two transformed gamma orientations.

Run from the repository root.
OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-14-trgamma-check.py

The profile gain uses the exact finite formula at fixed trial width.
The width grid can miss wins and the Poisson sum has a finite cutoff.
This check does not certify the global maximum. For a
higher-precision estimate of the same limiting hard probability use
2026-12-13-genbeta-probability.py and its documented truncation bounds.
"""
import os
for key in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[key] = "1"

import numpy as np
from scipy.special import digamma, gammaln, polygamma

SEED = 20261214
REPS, BATCH = 4096, 64
SIZES = (1024, 16384, 65536)
MARKS = 1024
WIDTHS = np.geomspace(1.25, 20., 65)
RATE, ENDPOINT = 1.7, 2.5


def sums(depths):
    # Each row contains centered log distances scaled by n*RATE.
    return np.column_stack([np.exp(-depths/tau).sum(axis=1) for tau in WIDTHS])


def profile(n, hard, sn):
    # At each tau, u=t/sn exactly. The remaining score is decreasing.
    kappa = np.broadcast_to(hard, sn.shape).copy()
    for _ in range(6):
        t = kappa*WIDTHS
        k = t/n
        score = 1/kappa-1/hard + WIDTHS/n*(np.log(t/sn)-digamma(1+k))
        slope = -1/kappa**2 + WIDTHS/n*(1/kappa-WIDTHS/n*polygamma(1, 1+k))
        assert np.all(slope < 0)
        kappa -= score/slope
    t = kappa*WIDTHS
    logu = np.log(t/sn)
    score = 1/kappa-1/hard + WIDTHS/n*(logu-digamma(1+t/n))
    assert np.max(np.abs(score)) < 2e-13
    r = kappa/hard-1
    gain = n*(np.log1p(r)-r-gammaln(1+t/n)) + t*(logu-1)
    return kappa, logu, gain


def direct(gaps, n, hard, kappa, logu, gain):
    # Full observations at every n, both orientations. Compare a grid peak
    # and the largest width to the original-scale log density minus the
    # inclusive fitted power or Pareto log density.
    e = (gaps[:n]/(n-np.arange(n))).cumsum()/RATE
    error = 0.
    for sign in (-1, 1):
        x = ENDPOINT*np.exp(sign*e)
        xh = x[0]
        hard_log = np.log(RATE*hard)-np.log(x)-RATE*hard*sign*np.log(x/xh)
        for j in (gain.argmax(), len(WIDTHS)-1):
            power = n*RATE/WIDTHS[j]
            shape = RATE*kappa[j]/power
            scale = xh*np.exp(sign*logu[j]/power)
            ratio = x/scale if sign == -1 else scale/x
            ll = (np.log(power)-np.log(x)-gammaln(shape)
                  + shape*power*np.log(ratio)-ratio**power)
            error = max(error, abs((ll-hard_log).sum()-gain[j]))
    assert error < 1e-7
    return error


def check(gaps, n, limit, s):
    # For exponential order statistics the successive spacings have
    # rates RATE*(n-j), j=0,...,n-1. Center at the first observation.
    j = np.arange(1, MARKS)
    depths = np.zeros((len(gaps), MARKS))
    depths[:, 1:] = np.cumsum(gaps[:, 1:MARKS]*n/(n-j), axis=1)
    omitted = (n-MARKS)*np.exp(-depths[:, -1]/WIDTHS[-1])
    assert omitted.max() < 1e-12
    sn = sums(depths)
    hard = n/gaps[:, 1:n].sum(axis=1, keepdims=True)
    kappa, logu, gain = profile(n, hard, sn)
    # Compare the lognormal face in the same log coordinate.
    all_depths = np.cumsum(gaps[:, :n]/(n-np.arange(n)), axis=1)
    normal = -.5*np.log(2*np.pi*all_depths.var(axis=1))-.5
    assert np.all(normal < np.log(hard[:, 0])-1)
    i = gain.max(axis=1).argmax()
    err = direct(gaps[i], n, hard[i, 0], kappa[i], logu[i], gain[i])

    row = np.arange(len(gaps))
    fit = gain.max(axis=1) > 0
    oracle = limit.max(axis=1) > 0
    jn, jl = gain.argmax(axis=1), limit.argmax(axis=1)
    t, tau = WIDTHS[jn], WIDTHS[jl]
    maxgain = limit[row, jl]
    rate = np.where(fit, kappa[row, jn], hard[:, 0])
    d = t*logu[row, jn]
    dlim = tau*np.log(tau/s[row, jl])
    correction = n*(rate-hard[:, 0])
    return np.column_stack((
        fit, oracle, gain[:, ::2].max(axis=1)>0,
        limit[:, ::2].max(axis=1)>0, np.sqrt(n)*(rate-1),
        np.abs(gain[row, jn]-maxgain), np.abs(d-dlim),
        np.abs(correction-tau-maxgain), np.abs(t*rate-tau),
        np.abs(1/t-1/tau), np.max(np.abs(gain-limit), axis=1)
    )), err


def main():
    rng = np.random.default_rng(SEED)
    rows = {n: [] for n in SIZES}
    maxerr = 0.
    for _ in range(REPS//BATCH):
        gaps = rng.exponential(size=(BATCH, max(SIZES)))
        marks = np.zeros((BATCH, MARKS))
        marks[:, 1:] = np.cumsum(gaps[:, 1:MARKS], axis=1)
        s = sums(marks)
        # Conditional expectation of the omitted Poisson sum at max width.
        assert WIDTHS[-1]*np.exp(-marks[:, -1]/WIDTHS[-1]).max() < 1e-13
        limit = WIDTHS*(np.log(WIDTHS/s)+np.euler_gamma-1)
        for n in SIZES:
            data, err = check(gaps, n, limit, s)
            maxerr = max(maxerr, err)
            rows[n].append(data)
    print("seed", SEED, "paired replicates", REPS, "marks", MARKS)
    print("maximum full original-density gain error, both orientations", maxerr)
    print("n finite limit mismatch coarse_finite coarse_limit mean_Z sd_Z median_sup_err")
    for n, data in rows.items():
        f, o, cf, co, z, *errors = np.vstack(data).T
        print(n, int(f.sum()), int(o.sum()), int((f != o).sum()),
              int(cf.sum()), int(co.sum()), *np.round(
                  [z.mean(), z.std(ddof=1), np.median(errors[-1])], 6))
    print("n common_soft median_absolute_errors: gain D rate_correction nk p/(n*lambda0)")
    for n, data in rows.items():
        values = np.vstack(data)
        soft = values[:, 0]*values[:, 1] > 0
        print(n, soft.sum(), *np.round(np.median(values[soft, 5:10], axis=0), 6))


if __name__ == "__main__":
    main()
