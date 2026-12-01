"""Gaussian truth, scalar and joint skew-normal likelihood fits."""
import csv
from pathlib import Path

import numpy as np
from scipy.optimize import brentq, minimize_scalar
from scipy.special import log_ndtr

B = np.sqrt(2 / np.pi)
K = (4 - np.pi) / 2
LOG2 = np.log(2)
LOG_SQRT_2PI = np.log(2 * np.pi) / 2


def logcdf_and_mills(u):
    logcdf = log_ndtr(u)
    return logcdf, np.exp(-u**2 / 2 - LOG_SQRT_2PI - logcdf)


def scalar_fit(x):
    if not (x.min() < 0 < x.max()):
        return np.nan

    def score(alpha):
        return np.dot(x, logcdf_and_mills(alpha * x)[1])

    bound = 1
    while score(-bound) < 0 or score(bound) > 0:
        bound *= 2
    return brentq(score, -bound, bound, xtol=1e-13)


def joint_fit(x, grid):
    mean, sd = x.mean(), x.std()
    y = (x - mean) / sd
    n = len(y)
    cache = {0.: (-0.5, 1., 0.)}

    def objective(alpha, eta, h):
        z = eta * y - h
        logcdf, mills = logcdf_and_mills(alpha * z)
        return np.log(eta) + np.mean(-z**2 / 2 + logcdf + LOG2), z, mills

    def profile(alpha):
        if alpha in cache:
            return cache[alpha][0]
        _, eta, h = cache[min(cache, key=lambda a: abs(a - alpha))]
        for _ in range(120):
            value, z, mills = objective(alpha, eta, h)
            slope = -z + alpha * mills
            weights = 1 + alpha**2 * mills * (alpha * z + mills)
            score = np.array([1 / eta + np.mean(y * slope), -slope.mean()])
            cross = -np.mean(y * weights)
            info = [[1 / eta**2 + np.mean(y**2 * weights), cross],
                    [cross, weights.mean()]]
            if np.max(np.abs(score)) < 2e-9:
                cache[alpha] = (value, eta, h)
                return value
            step = np.linalg.solve(info, score)
            for j in range(45):
                new_eta, new_h = np.array([eta, h]) + step * 0.5**j
                if new_eta > 0 and objective(alpha, new_eta, new_h)[0] >= value - 2e-15:
                    eta, h = new_eta, new_h
                    break
            else:
                break
        raise RuntimeError(f"nuisance solve failed at alpha={alpha}")

    values = [profile(a) for a in grid]
    for j in range(1, len(grid) - 1):
        if values[j] >= max(values[j - 1], values[j + 1]):
            result = minimize_scalar(lambda a: -profile(a),
                                     bounds=(grid[j - 1], grid[j + 1]),
                                     method="bounded", options={"xatol": 1e-7})
            if not result.success:
                raise RuntimeError(result.message)
    alpha = max(cache, key=lambda a: cache[a][0])
    value, eta, h = cache[alpha]
    face = max(LOG2 - 0.5 - np.log(np.sqrt(np.mean((y - endpoint)**2)))
               for endpoint in (y.min(), y.max()))
    if value <= face + 1e-12:
        return "face", np.nan, np.nan, np.nan, np.nan
    if abs(alpha) == max(grid):
        return "edge", np.nan, np.nan, np.nan, np.nan
    omega = sd / eta
    xi = mean + omega * h
    t = alpha / np.hypot(1, alpha)
    v = np.sqrt(1 - (B * t)**2)
    return "finite", alpha, xi + omega * B * t, omega * v, K * (B * t / v)**3


def main():
    rng = np.random.default_rng(613)
    grid = np.r_[-np.geomspace(32, .04, 22), 0., np.geomspace(.04, 32, 22)]
    fine_grid = np.sort(np.r_[grid, (grid[:-1] + grid[1:]) / 2, -64., 64.])
    with Path(__file__).with_name("fits.csv").open("w", newline="") as output:
        writer = csv.writer(output)
        writer.writerow(["n", "rep", "scalar_alpha", "joint_status", "alpha", "mean",
                         "sd", "skewness", "fine_status", "fine_alpha"])
        for n in (32, 128, 1024, 8192):
            for rep in range(300):
                x = rng.standard_normal(n)
                fit = joint_fit(x, grid)
                fine = joint_fit(x, fine_grid) if rep < 30 or fit[0] != "finite" else ("", "")
                writer.writerow([n, rep, scalar_fit(x), *fit, *fine[:2]])
            output.flush()
            print(f"finished n={n}", flush=True)


if __name__ == "__main__":
    main()
