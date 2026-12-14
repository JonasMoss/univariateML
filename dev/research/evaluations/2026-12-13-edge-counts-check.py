"""Finite-dimensional diagnostics for the complementary branch counts."""
from math import comb

import numpy as np


def classify(a, z):
    """Enumerate all principal systems, one row per input draw."""
    n, d = z.shape
    counts = np.zeros((n, d + 1), dtype=int)
    smallest = np.full(n, np.inf)
    convex = np.zeros(n, dtype=int)
    for mask in range(1 << d):
        s = (mask & (1 << np.arange(d))) != 0
        x = np.zeros_like(z)
        if s.any():
            x[:, s] = np.linalg.solve(a[np.ix_(s, s)], z[:, s].T).T
        r = z[:, ~s] - x @ a[~s, :].T
        assert (np.abs(x[:, s]) > 1e-11).all() and (np.abs(r) > 1e-11).all()
        active = (x[:, s] > 0).all(axis=1)
        # The convex sign must pick exactly one face, for every draw.
        convex += active & (r < 0).all(axis=1)
        keep = active & (r > 0).all(axis=1)
        counts[:, s.sum()] += keep
        if s.any():
            depth = (z[keep] * x[keep]).sum(axis=1)
            smallest[keep] = np.minimum(depth, smallest[keep])
    assert (convex == 1).all()
    b = np.zeros(n, dtype=int)
    for k in range(d):
        b = counts[:, k] - b
        assert ((0 <= b) & (b <= comb(d-1, k))).all()
    assert (counts[:, -1] == b).all()
    peak = (z > 0).all(axis=1)
    assert np.array_equal(counts[:, 0], peak)
    margin = (z[peak] / np.sqrt(np.diag(a))).min(axis=1)
    np.testing.assert_allclose(smallest[peak], margin**2, rtol=1e-10)
    return counts


def check():
    d = 6
    # All even totals. Half-integer cutoffs keep all candidates off the walls.
    a = .5 * (np.eye(d) + np.ones((d, d)))
    z = np.ones((1 + 2**(d-1), d))
    z[0] *= -1
    z[1:, 1:] += 2.**np.arange(d-1) / (.5 + np.arange(2**(d-1)))[:, None]
    counts = classify(a, z)
    assert np.array_equal(counts.sum(axis=1), 2*np.arange(len(z)))
    dual = classify(np.linalg.inv(a), np.linalg.solve(a, z.T).T)
    assert np.array_equal(counts, dual[:, ::-1])
    print("All 33 even counts in dimension 6 and dual support sizes passed.")
    rng = np.random.default_rng(20261213)
    for d in (2, 4, 6):
        b = rng.standard_normal((d, d))
        a = b @ b.T + np.eye(d)
        z = rng.multivariate_normal(np.zeros(d), a, size=40000)
        counts = classify(a, z)
        total = counts.sum(axis=1)
        se = total.std(ddof=1) / np.sqrt(len(z))
        print(f"d={d} mean={total.mean():.5f} SE={se:.5f} "
              f"Pr(any)={(total > 0).mean():.5f} Pr(peak)={counts[:, 0].mean():.5f}")
        assert abs(total.mean()-1) < 6*se


if __name__ == "__main__":
    check()
