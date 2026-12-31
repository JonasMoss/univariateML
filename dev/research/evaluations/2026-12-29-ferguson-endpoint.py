"""One-sided Ferguson confidence set from the endpoint note. Research example only."""

import math

import numpy as np


def lower_limit(x, alpha=.05):
    """Return the interval [lower_limit, 1] via its left endpoint."""
    x = np.asarray(x, dtype=float)
    if not 0 < alpha < 1 or x.ndim != 1 or not x.size or not np.all(np.abs(x) <= 1):
        raise ValueError("Require 0 < alpha < 1 and a nonempty vector on [-1,1].")
    n = x.size
    log_term = math.log(2) - math.log(alpha)
    bound = 8 * (.25 - np.mean(x < -.5) + math.sqrt(log_term / (2 * n)))
    bound = max(0., min(1., bound))
    m = max(16, math.ceil(32 * log_term / 9))
    if bound >= .5 or bound <= m / n:
        return 1 - bound
    # Scan bins from largest to smallest. Their indices are in units of 1/n.
    left = m
    while 2 * left / n < bound:
        left *= 2
    y = np.sort(1 - x)
    while left >= m:
        s = left / n
        width = math.ldexp(s, -18)
        a, b = np.searchsorted(y, s-width), np.searchsorted(y, 2*s+width, side="right")
        needed = (left + 3) // 4
        if b-a >= needed and np.any(y[a+needed-1:b] - y[a:b-needed+1] <= 2*width):
            return 1 - min(bound, 2*s)
        left //= 2
    return 1 - min(bound, m/n)


def sample(rng, k, n):
    x = rng.uniform(-1, 1, size=n)
    if k:
        mask = rng.random(n) < k
        width = k * math.exp(1 - k**-4)
        # Widths below floating-point resolution can collapse to a single center.
        x[mask] = 1 - k + width * rng.triangular(-1, 0, 1, mask.sum())
    return x


if __name__ == "__main__":
    # Repeated hits at a known center must survive the scan.
    n = 4096
    x = np.linspace(-1, 1, n)
    assert lower_limit(x) == 1 - 16/n
    for k in (16/n, 17/n, 32/n, 33/n, 64/n, 128/n):
        y = x.copy()
        y[-math.ceil(k*n):] = 1-k
        assert lower_limit(y) <= 1-k
    for alpha in (.01, .05, .2):
        assert lower_limit(np.zeros(5), alpha) == 0
    rng = np.random.default_rng(152)
    print("n   n*k    coverage  mean_width  n*mean_width")
    for n in (512, 2048, 8192):
        for k in (0., 8/n, 24/n, 64/n, .25, 1.):
            limits = np.array([lower_limit(sample(rng, k, n)) for _ in range(1000)])
            width = np.mean(1 - limits)
            print(f"{n:4d} {n*k:5.0f} {np.mean(limits <= 1-k):10.3f} {width:10.5f} {n*width:10.2f}")
