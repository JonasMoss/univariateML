"""Reproduce the moving-endpoint power experiment in restricted-fits.md."""
import math
import numpy as np


def spike_bounds(x, tau):
    """Distinct sorted samples in (0,1), one row per sample. Right endpoint 1."""
    n = x.shape[1]
    assert 1/n < tau < 1 - 1/n
    assert np.all(np.diff(x, axis=1) > 0)
    log_y = np.log((x[:, 1:] - x[:, :1]) / (1 - x[:, :1]))
    k = np.arange(2, n + 1)
    lo = (np.log(np.minimum(1, (k-1)/n + tau)) / log_y).max(axis=1)
    hi = (np.log(np.maximum(0, k/n - tau), where=k/n > tau,
                 out=np.full(n-1, -np.inf)) / log_y).min(axis=1)
    return lo, np.minimum(hi, 1)


def run(shape, n, rng, batches=100, size=1000):
    tau = math.sqrt(math.log1p(n)/n)
    hits = possible = both = outside = 0
    for _ in range(batches):
        u = np.sort(rng.random((size, n)), axis=1)
        x = u ** (1/shape)
        lo, hi = spike_bounds(x, tau)
        empirical = np.arange(1, n+1)/n
        truth = ((u >= empirical - tau) & (u <= empirical - 1/n + tau)).all(axis=1)
        hits += np.sum(lo < hi - 1e-10)
        possible += np.sum(lo <= hi + 1e-10)
        both += np.sum((lo < hi - 1e-10) & truth)
        outside += np.sum(~truth)
    print(f'{shape:g},{n},{tau:.6f},{size*batches},{hits},{possible},{both},{outside}')


if __name__ == '__main__':
    print('shape,n,tau,repetitions,strict,weak,strict_and_truth,truth_excluded')
    for shape in (2.1, 3, 5):
        for n in (10, 25, 50, 100, 200, 500):
            run(shape, n, np.random.default_rng([20261220, round(shape*10), n]))
