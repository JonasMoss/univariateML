"""Monte Carlo bounds for the Pareto IV limiting soft selection probability.

Run with OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 nice -n 10 python3
dev/research/evaluations/2026-12-13-pareto4-probability.py from the repo root.
NumPy and SciPy only. Diagnostic estimates, not interval arithmetic.

For t>1 maximize F=t*z-sum softplus(z-U_i/t), U_0=0. For t<=1 the
first penalty alone precludes a win. For weights w_i>=0 summing to 1,
Fenchel duality gives F<=sum w_i U_i - sum H(t w_i) for t w_i<=1,
where H is binary entropy. This bound is convex in t at fixed w, so
checking both endpoints can discard an entire interval. Any finite
prefix gives an upper bound. Negative dual tests need no optimizer.
For lower tests we use explicit trials and an allowance for unseen marks.

Tail allowances for one path, apart from floating-point errors:
  1. P(any U_j<c*j, j>=N) <= sum_{j>=N} exp(-j*(c-1-log c)).
     Off this event the omitted cost is <= exp(z-c*N/t)/(1-exp(-c/t)).
  2. For b/1.1 <= t <= b, b>=128, use w_j=(1-r)*r^j, r=exp(-1/b).
     Then sum w_j U_j=sum_{i>=1} r^i Exp_i. At theta=1/2 its log mgf
     is <= b*Li_2(1/2) < .583*b by summing the power series.
     Since H(p)>=-p log p+p-p^2 and t<=b, sum H(t w_j) is at least
     t*(1+r/(b*(1-r))-b*(1-r)/(1+r)) >= t*(1.5-1/b).
     Here 1/(exp(x)-1)>=1/x-1 and tanh(x/2)<=x/2.
     Thus P(a win in this interval) <= exp(-.09*b). Sum over
     b=128*1.1^j, j>=1, using a geometric majorant. Infinite dual
     sums converge absolutely a.s. by the strong law.
"""
import os
for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.special import expit, xlogy

SEED = 20261213
N = 384
C = 0.65
BATCH = 4096
BATCHES = 512
LEVELS = (4, 8, 16, 32, 64, 128, 256)
TOL = 1e-8


def entropy(p):
    return -xlogy(p, p) - xlogy(1-p, 1-p)


def template(t, n, p0):
    # Approximate optimizing probabilities at regular positive spacings.
    i = np.arange(n-1)
    lo, hi = -20., 20.
    for _ in range(50):
        mid = (lo+hi)/2
        if expit(mid-i/t).sum() < t-p0:
            lo = mid
        else:
            hi = mid
    p = np.r_[p0, expit(mid-i/t)]
    return p / p.sum()


def screen():
    # All cells of the initial grid, four candidates per cell.
    right = 2.**(np.arange(1, 7*LEVELS[0]+1)/LEVELS[0])
    left = right / 2**(1/LEVELS[0])
    weights = np.stack([[template(b, N, p) for p in (.65, .80, .93, .99)]
                        for b in right])
    assert (weights*right[:, None, None]).max() < 1
    threshold = np.minimum(*[entropy(weights*u[:, None, None]).sum(axis=2)
                             for u in (left, right)])
    return weights.reshape(-1, N), threshold


def refine(marks, row, j, level):
    # Each cell (j-1,j]/level in log2(t). Optimize its upper endpoint
    # on a prefix. Normalize the fitted sigmoid values to get a valid
    # dual even when Newton has not fully converged.
    t = 2.**(j/level)
    ratio = 2**(-1/level)
    depth = min(N, max(24, int(np.ceil(16*t.max()))))
    u = marks[row, :depth]
    shift = u/t[:, None]
    z = 1. + shift[:, 1]/2
    for _ in range(32):
        p = expit(z[:, None]-shift)
        error = t-p.sum(axis=1)
        if np.max(np.abs(error)) < 1e-10:
            break
        z += np.clip(error / np.maximum((p*(1-p)).sum(axis=1), 1e-12), -2, 2)
    else:
        raise ArithmeticError("increase Newton iterations")
    p *= (t/p.sum(axis=1))[:, None]
    assert p.max() <= 1
    value = (p*shift).sum(axis=1)
    upper = value - np.minimum(entropy(p).sum(axis=1), entropy(p*ratio).sum(axis=1))
    # The upper endpoint can witness a win. Check all available marks,
    # with two cutoffs to diagnose the unseen-mark allowance.
    possible = (value - entropy(p).sum(axis=1)) > -TOL
    k = np.flatnonzero(possible)
    lower = []
    for n in (N//2, N):
        sig = z[k, None] - marks[row[k], :n]/t[k, None]
        gain = t[k]*z[k] - np.logaddexp(0, sig).sum(axis=1)
        tail = np.exp(z[k]-C*n/t[k])/(-np.expm1(-C/t[k]))
        lower.append(row[k[gain-tail>TOL]])
    return upper > -TOL, lower


def experiment(marks, weights, threshold):
    scores = (marks @ weights.T).reshape(len(marks), len(threshold), -1)
    row, i = np.where((scores >= threshold-TOL).all(axis=2))
    j = i+1
    won = np.zeros((2, len(marks)), dtype=bool)
    results = []
    for level in LEVELS:
        active = len(row)
        keep = np.zeros(active, dtype=bool)
        # Group widths to keep the Newton arrays small.
        for octave in range(7):
            ix = np.flatnonzero((j>level*octave) & (j<=level*(octave+1)))
            for start in range(0, len(ix), BATCH):
                k = ix[start:start+BATCH]
                keep[k], lower = refine(marks, row[k], j[k], level)
                for mask, hit in zip(won, lower):
                    mask[hit] = True
        # A 192-mark lower witness using this bound can rarely be larger
        # than its 384-mark counterpart. Retain a path until both agree.
        uncertain = np.logical_or(~won[0, row], ~won[1, row])
        ix = np.flatnonzero(keep & uncertain)
        possible = won[1].copy()
        possible[row[ix]] = True
        results.append([*won.sum(axis=1), possible.sum(), active])
        row = np.repeat(row[ix], 2)
        j = np.repeat(2*j[ix], 2) - np.tile([1, 0], len(ix))
    return np.asarray(results)


def main():
    rng = np.random.default_rng(SEED)
    weights, threshold = screen()
    counts = np.zeros((len(LEVELS), 4), dtype=int)
    for _ in range(BATCHES):
        marks = rng.exponential(size=(BATCH, N))
        marks[:, 0] = 0.
        np.cumsum(marks, axis=1, out=marks)
        counts += experiment(marks, weights, threshold)
    n = BATCH*BATCHES
    print("seed", SEED, "paths", n)
    print("per_octave  soft192  soft384  possible384  cells_tested  freq384")
    for level, row in zip(LEVELS, counts):
        print(level, *row, f"{row[1]/n:.8f}")
    p = counts[-1, 1]/n
    print("Monte Carlo SE", np.sqrt(p*(1-p)/n))
    for nmark in (N//2, N):
        c = C-1-np.log(C)
        print("tail event bound", nmark, np.exp(-nmark*c)/(1-np.exp(-c)))
    x = .09*128*1.1
    print("t>128 bound", np.exp(-x)/(1-np.exp(-.1*x)))


if __name__ == "__main__":
    main()
