"""Reproduce the gamma-face selection experiment. NumPy and SciPy, no library fitter."""

import numpy as np
from scipy.special import digamma
from scipy.stats import levy_stable


def shape_root(mean_log, mean, free_rate):
    """Solve the gamma profile score by bisection in parallel with rate held at one or fitted."""
    def increasing(k):
        return (digamma(k) - np.log(k) + np.log(mean) if free_rate else digamma(k)) - mean_log

    lo = np.full_like(mean_log, 1e-5)
    hi = np.full_like(mean_log, 1e4)
    assert np.all(increasing(lo) < 0) and np.all(increasing(hi) > 0)
    for _ in range(60):
        mid = (lo + hi) / 2
        left = increasing(mid) < 0
        lo, hi = np.where(left, mid, lo), np.where(left, hi, mid)
    assert np.max(np.abs(increasing(mid))) < 1e-10
    return mid


def frequencies(rng, p, n, batches=32, size=128):
    wins = np.zeros(4, dtype=int)
    for _ in range(batches):
        x = rng.gamma(shape=p, size=(size, n))
        mean = x.mean(axis=1)
        mean_log = np.log(x).mean(axis=1)
        inverse = (1 / x).mean(axis=1)
        for j in range(4):
            # Bit 0 frees the rate. Bit 1 frees the shape.
            shape = shape_root(mean_log, mean, j & 1) if j & 2 else p
            rate = shape / mean if j & 1 else 1
            wins[j] += np.count_nonzero((shape - 1) * inverse >= rate)
    if p <= 1:
        assert not wins[:2].any()
    return wins / (size * batches)


if __name__ == "__main__":
    rng = np.random.default_rng(151)
    print("shape     n     fixed    rate   shape    both   limit")
    for p in (.75, 1., 1.25, 1.5, 1.75, 2., 4.):
        prob = 0 if p <= 1 else 1 - 1 / min(p, 2)
        if 1 < p < 2:
            # S1 with full right skew and zero centering at the mean.
            assert abs(levy_stable.sf(0, p, 1) - prob) < 1e-10
        for n in (128, 4096):
            counts = frequencies(rng, p, n)
            print(f"{p:5.2f} {n:5d}", *(f"{v:7.4f}" for v in (*counts, prob)), flush=True)
