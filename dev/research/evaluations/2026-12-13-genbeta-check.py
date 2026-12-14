"""Held-scale generalized beta boundary contrasts. Requires NumPy, SciPy and mpmath.

Use Y=-log(X/b). Sample sizes share random draws within each experiment.
These are local comparisons. The finite width grid in the shifted case
may miss positive gains and does not identify a global maximizer.
"""
import os
from math import log, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import mpmath as mp
import numpy as np
from scipy.optimize import brentq
from scipy.special import betaln, digamma, gammaln, polygamma

SEED, REPS = 20261213, 2048
SIZES = (1024, 16384)
WIDTHS = np.geomspace(1.6, 16, 33)


def gamma_check(y, q):
    # Unit rate truth. Common direction in (r,q,u), r=pa+(q-1)a/2, u=a^2.
    n = len(y)
    v = np.array([.3, -.2, 1.])
    dr, dq, u = v/sqrt(n)
    a, shape = sqrt(u), q+dq
    rate = 1+dr-(shape-1)*a/2
    p = rate/a
    logy = np.log(y)
    ll = (log(a)-betaln(p, shape)-rate*y
          + (shape-1)*np.log(-np.expm1(-a*y)))
    truth = -gammaln(q)+(q-1)*logy-y
    gain = (ll-truth).sum()

    k = (q-1)/24
    trig = polygamma(1, q)
    cross = -2*k*q*(q+1)
    info = np.array([[q, -1, cross], [-1, trig, k*(2*q+1)],
                     [cross, k*(2*q+1), 2*k*k*q*(q+1)*(2*q+3)]])
    score = np.array([q-y.mean(), logy.mean()-digamma(q),
                      k*((y*y).mean()-q*(q+1))])*sqrt(n)
    ref = v @ score - .5*v @ info @ v
    # Compare the free-q gamma fit's local sign rule to the efficient score.
    gap = log(y.mean())-logy.mean()
    qfit = brentq(lambda z: log(z)-digamma(z)-gap, .01, 100)
    fit_sign = (qfit-1)*(y.var()/y.mean()**2-1/qfit) > 0
    efficient = score[2]-info[2, :2] @ np.linalg.solve(info[:2, :2], score[:2])
    return abs(gain-ref), fit_sign, efficient > 0


def shifted(marks, gaps, n):
    # c=lambda0=1. Center at the first mark. Exact exponential order
    # spacings after centering have rates (n-i)/n for i=1,...,n-1.
    j = np.arange(len(marks))
    finite = np.cumsum(gaps[:len(marks)]*n/(n-j))
    tau = WIDTHS
    s = np.exp(-marks[:, None]/tau).sum(axis=0)
    sn = np.exp(-finite[:, None]/tau).sum(axis=0)
    assert (n-len(marks))*np.exp(-finite[-1]/tau[-1]) < 1e-12
    limit = tau*(np.log(tau/s)+np.euler_gamma-1)

    # Exact hard MLE from all spacings. For t=kappa*tau, profile u=t/S_n
    # and solve the local rate score by Newton iteration. Only exponentially
    # small terms in the exact likelihood are dropped (see precision_check).
    hard = n/gaps[1:n].sum()
    rate = np.full_like(tau, hard)
    for _ in range(5):
        p = rate*tau/n
        logu = np.log(rate*tau/sn)
        score = 1/rate-1/hard + tau/n*(logu-digamma(1+p))
        slope = -1/rate**2 + tau/n*(1/rate-tau/n*polygamma(1, 1+p))
        assert np.all(slope < 0)
        rate -= score/slope
    assert np.max(abs(score)) < 1e-12
    t = rate*tau
    logu = np.log(t/sn)
    assert np.min(n/tau+logu) > 50 and np.max(t/n) < .1
    e = rate/hard-1
    gain = n*(np.log1p(e)-e-gammaln(1+t/n))+t*(logu-1)
    k = gain.argmax()
    correction = abs(n*(rate[k]-hard)-(tau[k]+limit[k]))
    return (gain[k] > 0, limit.max() > 0, np.max(abs(gain-limit)),
            abs(gain[k]-limit.max()), correction, limit[::2].max() > 0)


def precision_check():
    # At Ymin>=1, q=u*exp(a*Ymin)>exp(50), a>=64, p<.1.
    # Gautschi bounds give |log Gamma(q+p)-log Gamma(q)-p log q|<=p/q.
    # For z<=exp(-a), 0<=-log(1-z)/z-1<=z/(1-z).
    # Check a direct high-precision beta evaluation at the smallest a.
    with mp.workdps(90):
        for q0 in (.5, 2.):
            for n in SIZES:
                shape = q0-.2/sqrt(n)
                a = sqrt(1/sqrt(n))
                p = (1+.3/sqrt(n))/a-(shape-1)/2
                assert n*abs(betaln(p, shape)-mp.log(mp.beta(p, shape))) < 1e-9
        n, a = 1024, 64
        y0 = mp.mpf(1)
        rate = mp.mpf("1.05")
        p, u = rate/a, mp.mpf(3)
        q = u*mp.exp(a*y0)
        exact = (mp.log(a/mp.beta(p, q))-rate*y0
                 + (q-1)*mp.log1p(-mp.exp(-a*y0)))
        approx = mp.log(rate)+p*mp.log(u)-mp.loggamma(1+p)-u
        assert n*abs(exact-approx) < mp.mpf("1e-22")


if __name__ == "__main__":
    precision_check()
    rng = np.random.default_rng(SEED)
    print(f"seed {SEED}, {REPS} paired draws")
    print("gamma q n median_abs_error p90_abs_error fit_positive efficient_positive mismatch")
    for q in (.5, 2.):
        rows = {n: [] for n in SIZES}
        for _ in range(REPS):
            y = rng.gamma(q, size=max(SIZES))
            for n in SIZES:
                rows[n].append(gamma_check(y[:n], q))
        for n, data in rows.items():
            err, fit, oracle = np.array(data).T
            print(q, n, *np.round(np.quantile(err, [.5, .9]), 6),
                  int(fit.sum()), int(oracle.sum()), int((fit != oracle).sum()), flush=True)

    print("shifted n finite_wins limit_wins coarse_limit_wins mismatch "
          "median_max_error median_peak_error median_rate_error_on_finite_wins")
    rows = {n: [] for n in SIZES}
    at_three = 0
    for _ in range(REPS):
        gaps = rng.exponential(size=max(SIZES))
        gaps[0] = 0
        marks = gaps[:1024].cumsum()
        at_three += int(np.exp(-marks/3).sum() < 3*np.exp(np.euler_gamma-1))
        for n in SIZES:
            rows[n].append(shifted(marks, gaps, n))
    for n, data in rows.items():
        fit, oracle, err, peak, correction, coarse = np.array(data).T
        print(n, int(fit.sum()), int(oracle.sum()), int(coarse.sum()),
              int((fit != oracle).sum()), *np.round([np.median(err), np.median(peak),
                  np.median(correction[fit > 0])], 6))
    print(f"limit wins at tau=3: {at_three}/{REPS} = {at_three/REPS:.6f}")
