"""Worst size of Wilks sets for a Poisson mean and a binomial probability, by exact sums. Needs numpy and scipy; seconds."""
import numpy as np
from scipy.special import xlogy
from scipy.stats import binom, poisson

CUTS = (3.8415, 4.2306, 5.9915, 6.15, 6.19, 6.2)


def worst(D, P, grid, x):
    best = {c: (0, 0) for c in CUTS}
    for g in np.array_split(grid, 60):
        d, p = D(x[:, None], g), P(x[:, None], g)
        for c in CUTS:
            s = (p * (d > c)).sum(0)
            best[c] = max(best[c], (s.max(), g[s.argmax()]))
    return best


# lam is the mean of the total count, n times the Poisson mean, so the result holds at every n
lam = np.unique(np.r_[np.geomspace(1e-4, 300, 40001), np.arange(.5, 8, 1e-4)])
r = worst(lambda x, l: 2 * (xlogy(x, x) - xlogy(x, l) - x + l), poisson.pmf, lam, np.arange(520))
for c, (s, a) in r.items():
    print(f'poisson cutoff {c}: worst size {s:.4f} at total mean {a:.3f}')
for n in (50, 500):
    r = worst(lambda x, q: 2 * (xlogy(x, x / n) + xlogy(n - x, 1 - x / n) - xlogy(x, q) - xlogy(n - x, 1 - q)),
              lambda x, q: binom.pmf(x, n, q), np.linspace(1e-5, .5, 40001), np.arange(n + 1))
    for c in (3.8415, 6.2):
        print(f'binomial n={n} cutoff {c}: worst size {r[c][0]:.4f} at np = {n * r[c][1]:.3f}')
