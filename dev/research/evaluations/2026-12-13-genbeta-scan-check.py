"""Seeded diagnostics for the generalized beta scan at exponential truth.

Run with OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 ...
These are grid maxima of scores, not fits of the finite likelihood.
L=log n. Direct empirical scans use [0,L] because the proof's trimmed
window is empty at these n. Long Gaussian paths use the stationary
moving-average approximation. No output is a certification of the limit.
"""
import os
for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.fft import rfft, irfft, next_fast_len
from scipy.integrate import quad
from scipy.special import digamma, polygamma, zeta

SEED = 20261213
STEP = 1/8
I = 2*zeta(3.)
KAPPA = np.sqrt(zeta(2.)/zeta(3.)-5/4)


def kernel(v):
    x = np.exp(v)
    f = np.log(-np.expm1(-x))
    g = np.exp(v/2)/np.sqrt(I)
    return g*f, g*(.5*f+x/np.expm1(x))


def summarize(label, L, batches):
    # Check the discrete scan against a grid twice as coarse on the same path.
    # Do not interpolate. Both grids contain the endpoints.
    scores = []
    for X in batches:
        n, m = X.shape
        assert m % 2 == 1 and np.isfinite(X).all()
        row = np.arange(n)
        j = np.abs(X).argmax(axis=1)
        value = X[row, j]
        coarse = X[row, 2*np.abs(X[:, ::2]).argmax(axis=1)]
        height = value**2/2 - np.log(L*KAPPA/np.pi)
        scores.append(np.column_stack((height, j/(m-1), value > 0,
                                       (value**2-coarse**2)/2,
                                       (value > 0) != (coarse > 0))))
    H, U, P, err, switched = np.concatenate(scores).T
    assert err.min() >= -1e-12
    # Uniform location should have quarter masses, positive sign should be fair.
    quartiles = np.histogram(U, bins=np.linspace(0, 1, 5))[0]/len(U)
    rates = [np.mean(H <= x) for x in (-1, 0, 1)]
    rates += [np.median(H), U.mean(), *quartiles, P.mean(),
              np.mean(P[U < .5]), np.mean(P[H <= np.median(H)]),
              np.quantile(err, .95), switched.mean()]
    print(f"{label:16s} {L:9.4f} {len(H):5d}",
          " ".join(f"{x:.4f}" for x in rates), flush=True)


def stationary(rng, L, reps):
    # A convolution of independent Gaussian increments on the log axis.
    # Reversal of the white-noise time leaves its law unchanged. Keep only
    # valid indices so the endpoints have full variance and there is no wrap.
    v = np.arange(-64., 5.+STEP/2, STEP)
    h, dh = kernel(v)
    np.testing.assert_allclose(STEP*np.array([h@h, dh@dh]), [1., KAPPA**2],
                               rtol=1e-10, atol=1e-12)
    size = int(L/STEP)+1
    count = size+len(h)-1
    fft_size = next_fast_len(count, real=True)
    filt = rfft(h*np.sqrt(STEP), fft_size)
    block = min(256, 2**20//fft_size)
    for start in range(0, reps, block):
        noise = rng.normal(size=(min(block, reps-start), count))
        path = irfft(rfft(noise, fft_size)*filt, fft_size)
        yield path[:, len(h)-1:count]


def f(x):
    return np.log(-np.expm1(-x))


def empirical(rng, n, reps):
    # At Y~Exp(1), exp(-aY)~Beta(1/a,1). The score for the rate is
    # 1-Y. Differentiate E_rate[f(aY)] for its covariance with f(aY).
    L = np.log(n)
    t = np.linspace(0, L, 2*int(np.ceil(L/(2*STEP)))+1)
    a = np.exp(t)
    mean = digamma(1.)-digamma(1+1/a)
    var = polygamma(1, 1.)-polygamma(1, 1+1/a)
    cov = -polygamma(1, 1+1/a)/a
    assert np.all(var > cov**2)
    raw = np.empty((reps, len(a)))
    adjusted = np.empty_like(raw)
    for i in range(reps):
        Y = np.sort(rng.exponential(size=n))
        end = np.searchsorted(Y, 36./a)
        # Terms beyond the cutoff have magnitude <= -log(1-exp(-36)).
        # Evaluate with log1p on the right tail for small relative error.
        total = np.empty_like(a)
        for j, (b, k) in enumerate(zip(a, end)):
            x = b*Y[:k]
            mid = np.searchsorted(x, .5)
            total[j] = f(x[:mid]).sum()+np.log1p(-np.exp(-x[mid:])).sum()
        if i == 0:
            direct = np.array([f(b*Y).sum() for b in a])
            np.testing.assert_allclose(total, direct, rtol=1e-12, atol=n*1e-15)
        score = total-n*mean
        raw[i] = score/np.sqrt(n*I/a)
        adjusted[i] = (score-cov*(n-Y.sum()))/np.sqrt(n*(var-cov**2))
    summarize(f"raw n={n}", L, [raw])
    summarize(f"project n={n}", L, [adjusted])


if __name__ == "__main__":
    print(f"seed {SEED}, step <= {STEP}, I {I:.10f}, kappa {KAPPA:.10f}")
    print("label                    L  reps F(-1) F(0) F(1) medianH meanU "
          "Q1 Q2 Q3 Q4 pos posEarly posLow q95GridLoss signSwitch")
    print("Gumbel F(-1),F(0),F(1),median",
          np.exp(-np.exp(-np.array([-1., 0., 1.]))), -np.log(np.log(2.)))
    # Verify the rate projection at a=1 with the original exponential law.
    direct_cov = quad(lambda y: f(y)*(1-y)*np.exp(-y), 0, np.inf)[0]
    np.testing.assert_allclose(direct_cov, -polygamma(1, 2.), atol=1e-10)
    seeds = np.random.SeedSequence(SEED).spawn(5)
    for seed, (n, reps) in zip(seeds, [(1024, 2048), (65536, 512)]):
        empirical(np.random.default_rng(seed), n, reps)
    for seed, (L, reps) in zip(seeds[2:], [(64, 8192), (1024, 4096), (16384, 1024)]):
        summarize("stationary", L, stationary(np.random.default_rng(seed), L, reps))
