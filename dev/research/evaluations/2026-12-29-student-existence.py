"""Reproduce the sample-only Student tests for #134. Python 3, NumPy and SciPy.

Run this file to check the stored counts, or pass --write to regenerate them.
This measures floating-point decisions. See the companion rational checks
for rigorous certificates on selected samples.
"""
from collections import Counter
import csv
from functools import lru_cache
from pathlib import Path
import sys

import numpy as np
from scipy.special import kl_div


HERE = Path(__file__).resolve().parent
BASELINE = HERE / "2026-11-27-checkable-math-data" / "simulation.csv"
OUTPUT = Path(__file__).with_suffix(".csv")
GRID = np.r_[0., 2.**np.arange(-12, -5), np.arange(1, 33)/32]
MARGIN = 1e-9
SIZES = (10, 30, 100)


@lru_cache(maxsize=None)
def rank_pairs(n):
    i, j = np.triu_indices(n, 1)
    distance = (j-i).astype(float)
    b = (distance*(n-distance))**2
    return i, j, b/b.sum()


def escape_margin(z2, p, b):
    """Worst interval after choosing a common mixture for its two ends."""
    # kl_div adds -q+p, whose sum vanishes. For the other entropy it
    # evaluates g(y) directly. Disallow nearly singular infinity weights.
    q = (1-GRID[:, None])*p + GRID[:, None]*b
    divergence = kl_div(q, p).sum(axis=1)
    x = GRID[1:-1, None]
    u = 1 - (x/(1-x) * (1-GRID))[..., None]*(z2-1)
    costs = np.full((len(GRID), len(GRID)), np.inf)
    costs[0, 0] = np.mean((z2-1)**2)/2
    costs[-1, -1] = divergence[-1]
    costs[1:-1] = divergence/x + (1-x)/x**2 * kl_div(u, 1).mean(axis=2)
    costs[1:-1][u.min(axis=2) <= MARGIN] = np.inf
    slack = (1-GRID/6-GRID**3/20)[:, None] - costs
    return np.minimum(slack[:-1], slack[1:]).max(axis=1).min()


def classify(sample):
    """Study rule for finite samples. Return 'gap' when a test defers."""
    x, counts = np.unique(sample, return_counts=True)
    n = len(sample)
    if n == 0 or not np.isfinite(x).all():
        raise ValueError("expected a nonempty finite sample")
    if 2*counts.max() > n:
        return "unbounded"
    if 2*counts.max() == n:
        return "critical"
    data = np.repeat(x, counts)
    residual = data-data.mean()
    ss = np.sum(residual**2)
    z2 = residual**2 * (n/ss)
    if np.mean(z2**2) > 3+MARGIN:
        return "finite"
    if len(x) != n:
        return "gap"
    i, j, b = rank_pairs(n)
    p = (x[j]-x[i])**2 / (n*ss)
    return "normal" if escape_margin(z2, p, b) > MARGIN else "gap"


def panel(samples):
    counts = Counter(classify(row) for row in samples)
    assert not (counts.keys() - {"finite", "normal", "gap"})
    return [counts[name] for name in ("finite", "normal", "gap")]


def simulation():
    yield ["study", "df", "n", "samples", "finite", "normal", "gap"]
    # Replay the exact design and RNG order in the November pilot, which
    # drew std before lst. Verify the earlier finite count in every cell.
    rng = np.random.default_rng(42520261127)
    with BASELINE.open() as source:
        for row in csv.DictReader(source):
            if row["family"] not in ("std", "lst"):
                break
            df, n, reps = map(int, (row["parameters"], row["n"], row["repetitions"]))
            draws = rng.standard_t(df, size=(reps, n))
            if row["family"] == "lst":
                counts = panel(draws)
                assert counts[0] == int(row["attain"]) and int(row["escape"]) == 0
                assert sum(counts[1:]) == int(row["gap"])
                yield ["replay", df, n, reps, *counts]

    rng = np.random.default_rng(13420261229)
    for df in (1, 3, 12, "inf"):
        for n in SIZES:
            size = (1000, n)
            draws = rng.normal(size=size) if df == "inf" else rng.standard_t(df, size=size)
            yield ["fresh", df, n, size[0], *panel(draws)]


if __name__ == "__main__":
    rows = list(simulation())
    if sys.argv[1:] == ["--write"]:
        with OUTPUT.open("w", newline="") as dest:
            csv.writer(dest, lineterminator="\n").writerows(rows)
    with OUTPUT.open() as source:
        assert list(csv.reader(source)) == [list(map(str, row)) for row in rows]
    for row in rows:
        print(*row)
