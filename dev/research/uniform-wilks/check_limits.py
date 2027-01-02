"""Checks for limits.md, in a few seconds.

1. The spike model: (N) and (F) hold, but the cutoff is 2 log 20 + 2 log 10 and not the 2 log 20 of its limit experiment.
2. The shifted exponential with free rate: a product of a Poisson and a Gaussian limit, chi^2_2 for the shift and chi^2_3 for both.
3. The form of the limit likelihood in Proposition 1, for a model with jumps: sums of n terms against the Poisson formula.
"""
import numpy as np
from scipy.stats import chi2

rng = np.random.default_rng(1)
N, REPS = 1000, 40000


def spike(n=50, width=1e-9, height=10.0):
    """Density proportional to exp(-(x-t)) {1 + (height-1) 1[x-t < width]} on x > t, truth t = 0."""
    x = np.sort(rng.exponential(size=(REPS, n)), 1)
    def loglik(t):
        y = x - t[:, None]
        value = np.where(y >= 0, -y + np.log(height) * (y < width), -np.inf).sum(1)
        return value - n * np.log1p((height - 1) * -np.expm1(-width))
    # between observations the likelihood increases in t, so only walls at x_(1), or just below it, compete
    full = np.maximum(loglik(x[:, 0]), loglik(x[:, 0] - 2 * width))
    return 2 * (full - loglik(np.zeros(REPS)))


def shifted():
    low = rng.exponential(size=REPS) / N                       # smallest observation
    rest = rng.gamma(N - 1, size=REPS) / N                     # mean minus smallest observation
    mean = low + rest
    full = -N * np.log(rest) - N
    return 2 * (full + N * np.log(mean) + N), 2 * (full + N * mean)


def jumps(mu=3.0, factor=4.0):
    """p multiplies the uniform density by `factor` on a set of mass mu/n and lowers it elsewhere."""
    a = mu / N
    k = rng.binomial(N, a, REPS)
    exact = k * np.log(factor) + (N - k) * np.log((1 - factor * a) / (1 - a))
    y = 2 * (np.sqrt(factor) - 1)                              # size of the jump, intensity mu
    d2 = mu * (np.sqrt(factor) - 1) ** 2                       # limit of n h^2, no Gaussian variance except the drift below
    m = rng.poisson(mu, REPS)
    limit = -d2 + y * (m - mu) + m * (2 * np.log1p(y / 2) - y)
    return exact, limit


if __name__ == "__main__":
    d = spike()
    c = 2 * np.log(20)
    print(f"spike model: 95% quantile {np.quantile(d, .95):.2f}, predicted {c + 2 * np.log(10):.2f}; size of {c:.2f}: {np.mean(d > c):.3f}")
    a, b = shifted()
    print(f"shifted exponential: quantiles {np.quantile(a, .95):.2f} {np.quantile(b, .95):.2f}, predicted {chi2.ppf(.95, 2):.2f} {chi2.ppf(.95, 3):.2f}")
    e, l = jumps()
    q = (.1, .25, .5, .75, .95)
    print("jump model, quantiles of the log-likelihood ratio:", np.quantile(e, q).round(2), "limit", np.quantile(l, q).round(2))
