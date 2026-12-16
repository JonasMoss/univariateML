"""Check the likelihood expansion and clearance in jump.md, not a global solver.

Use known mu=0, e0=a0=1, alpha0=1. Compare the contact fit with the
interior candidate predicted by the score at truth, on positive-score
replicates. Evaluate the full likelihood and endpoint derivative directly.
"""
import numpy as np


def study(gev, n, seed=1463, repetitions=512):
    rng = np.random.default_rng(seed)
    information = (1 - np.euler_gamma)**2 + np.pi**2 / 6 if gev else 1.
    errors = []
    for start in range(0, repetitions, 16):
        size = min(16, repetitions - start), n
        d = rng.exponential(size=size) if gev else rng.random(size)
        score = 1 + (1 - d if gev else 1) * np.log(d)
        z = score.sum(axis=1) / np.sqrt(n)
        active = z > 0
        z = z[active]
        d = d[active]
        if not len(z):
            continue
        distance = d.min(axis=1)
        maximum = 1 - distance
        v = z / information
        delta = v / np.sqrt(n)
        gap = delta / n
        e = maximum + gap
        # Work on the gap scale to avoid subtracting nearly equal endpoints.
        residual = d - distance[:, None]
        t = residual + gap[:, None]
        log_ratio = np.log(t / e[:, None])
        gain = n * (np.log1p(delta) - np.log1p(gap / maximum))
        gain += delta * log_ratio.sum(axis=1)
        derivative = -(1 + delta) / e + delta * (1 / t).mean(axis=1)
        if gev:
            power = np.exp((1 + delta[:, None]) * log_ratio)
            gain -= (power - residual / maximum[:, None]).sum(axis=1)
            derivative -= (1 + delta) * (
                power * (1 / t - 1 / e[:, None])).mean(axis=1)
        errors.extend(zip(abs(gain - z * v / 2), abs(derivative)))
    return len(errors), np.median(errors, axis=0)


if __name__ == "__main__":
    print("family n positive median_abs_gain_error median_abs_endpoint_score_per_obs")
    for gev in (False, True):
        previous = None
        for n in (256, 4096, 65536):
            count, medians = study(gev, n)
            print("GEV" if gev else "GPD", n, count, *medians.round(5))
            assert 180 < count < 335 and np.all(np.isfinite(medians))
            if previous is not None:
                assert np.all(medians < previous)
            previous = medians
        assert medians[0] < 0.05 and medians[1] < 0.06
