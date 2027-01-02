"""Checks for limits.md, in a few seconds.

1. The spike model: (N) and (F) hold, but the cutoff is 2 log 20 + 2 log 10 and not the 2 log 20 of its limit experiment.
2. The shifted exponential with free rate: a product of a Poisson and a Gaussian limit, chi^2_2 for the shift and chi^2_3 for both.
3. The form of the limit likelihood in Proposition 1, for a model with jumps: sums of n terms against the Poisson formula.
4. Lost mass: (1-t^2) N(t,1) + t^2 (point mass) at t = 0, where D tends to Z^2/3 and not to Z^2.
5. Proposition 5: the loss of a grid point for random knees, against its bound.
"""
import numpy as np
from scipy.special import log_ndtr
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


def lost_mass(n=2000):
    mean = rng.standard_normal(REPS) / np.sqrt(n)
    t = np.linspace(-.3, .3, 6001)
    best = np.zeros(REPS)
    for i in range(0, REPS, 500):
        best[i:i + 500] = (n * (np.log1p(-t**2) + mean[i:i + 500, None] * t - t * t / 2)).max(1)
    return 2 * best


def knees(mu=4.0, rho=.02, reps=1000):
    """Largest loss / bound over random fits with l >= 0."""
    worst = {}
    for name, r, kappa in (("transformed gamma", lambda y: np.exp(np.minimum(-y, 600)), np.euler_gamma),
                           ("Burr", lambda y: np.logaddexp(0, -y), 0), ("ex-Gaussian", lambda y: -log_ndtr(y), 0)):
        ratio = []
        for _ in range(reps):
            u = rng.uniform(-15, 60, rng.poisson(75 * mu))
            u = u[rng.random(len(u)) < np.exp(-r(u))]
            c = r(u).sum() - mu * kappa
            fit = lambda s, w: mu * (s + kappa * w) + c - r((u - s) / w).sum() if w > 0 else mu * s + c if s <= u.min() else -np.inf
            for _ in range(12):
                s, w = rng.uniform(-2, 2), rng.choice([0, rng.uniform(0, .01), rng.uniform(0, 3)])
                if fit(s, w) >= 0:
                    near = fit(s - rng.uniform(1, 2) * rho, 0 if w <= rho**2 else w - rng.uniform() * rho**2)
                    ratio.append((fit(s, w) - near) / (mu * (2 * rho + kappa * rho**2)))
        worst[name] = f"{max(ratio):.3f} of {len(ratio)}"
    return worst


if __name__ == "__main__":
    d = spike()
    c = 2 * np.log(20)
    print(f"spike model: 95% quantile {np.quantile(d, .95):.2f}, predicted {c + 2 * np.log(10):.2f}; size of {c:.2f}: {np.mean(d > c):.3f}")
    a, b = shifted()
    print(f"shifted exponential: quantiles {np.quantile(a, .95):.2f} {np.quantile(b, .95):.2f}, predicted {chi2.ppf(.95, 2):.2f} {chi2.ppf(.95, 3):.2f}")
    e, l = jumps()
    q = (.1, .25, .5, .75, .95)
    print("jump model, quantiles of the log-likelihood ratio:", np.quantile(e, q).round(2), "limit", np.quantile(l, q).round(2))
    print(f"lost mass: quantile {np.quantile(lost_mass(), .95):.3f}, predicted {chi2.ppf(.95, 1) / 3:.3f}")
    print("knees, largest loss relative to the bound:", knees())
