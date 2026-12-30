"""Reproduce the two Huber filter and stationary state checks in #88.

Requires NumPy and SciPy. Pass --simulate for paired finite-grid diagnostics.
"""
import argparse
import os

for name in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.integrate import quad, quad_vec
from scipy.linalg import expm, solve_continuous_lyapunov


def filter_value(normal, r):
    if normal:
        return r**2 * np.exp(-r/2) / np.sqrt(24)
    return -np.sqrt(5) * np.exp(-r/2) * np.expm1(-r)**2


def correlation(normal, h):
    if normal:
        return np.exp(-h/2) * (1 + h/2 + h**2/12)
    return (10*np.exp(-h/2) - 5*np.exp(-3*h/2) + np.exp(-5*h/2)) / 6


def direct(normal, h):
    """Integrate the unnormalized likelihood kernels at times 0,h or 1,exp(h)."""
    if normal:
        def integrand(x):
            return x**2 * (x-h)**2 * np.exp(-x) / 2
        return quad(integrand, h, np.inf, epsabs=1e-15)[0] / (12*np.exp(-h/2))
    u = np.exp(h)

    def integrand(x):
        return (1-x)**2 * (u-x)**2 / (4*u)
    return quad(integrand, 0, 1)[0] / (u**1.5/20)


def state(normal):
    # Ascending coefficients, excluding the monic cubic term.
    coeff = np.array([1/8, 3/4, 3/2] if normal else [15/8, 23/4, 9/2])
    a = np.array([[0, 1, 0], [0, 0, 1], -coeff])
    b = np.array([0, 0, 1/np.sqrt(6) if normal else -2*np.sqrt(5)])
    v, w = (1/12, 1/16) if normal else (5/12, 115/48)
    p = np.array([[1, 0, -v], [0, v, 0], [-v, 0, w]])
    return a, b, p


def check(normal):
    a, b, p = state(normal)
    np.linalg.cholesky(p)
    np.testing.assert_allclose(a @ p + p @ a.T + np.outer(b, b), 0, atol=1e-14)
    np.testing.assert_allclose(solve_continuous_lyapunov(a, -np.outer(b, b)), p,
                               rtol=0, atol=1e-13)
    errors = []
    for h in (0, .001, .1, .5, 1, 2, 5, 9, 15):
        target = correlation(normal, h)
        gram = quad(lambda r: filter_value(normal, r) * filter_value(normal, r+h),
                    0, np.inf, epsabs=1e-13, epsrel=1e-13)[0]
        f = expm(h*a)
        errors.extend([abs(direct(normal, h) - target), abs(gram - target),
                       abs((f @ p)[0, 0] - target), abs((f @ b)[0] - filter_value(normal, h))])
    assert max(errors) < 2e-12, errors
    for dt in (1/32, 1/4, 1):
        f = expm(dt*a)
        q = p - f @ p @ f.T
        np.linalg.cholesky(q)
        integral = quad_vec(lambda r: np.outer(expm(r*a) @ b, expm(r*a) @ b), 0, dt)[0]
        np.testing.assert_allclose(q, integral, rtol=0, atol=2e-14)
    print("Normal" if normal else "Laplace", "max absolute error", f"{max(errors):.3g}")


def simulate(normal, seed, paths=4096):
    """Compare nested grids on exactly the same stationary paths."""
    rng = np.random.default_rng(seed)
    a, _, p = state(normal)
    dt = 1/32
    # Run the normal convolution in reversed time. Store the original coordinate.
    grid = np.arange(80, -6-dt/2, -dt) if normal else np.arange(-40, 4+dt/2, dt)
    f = expm(dt*a)
    q = p - f @ p @ f.T
    root = np.linalg.cholesky((q + q.T)/2)
    x = rng.standard_normal((paths, 3)) @ np.linalg.cholesky(p).T
    gains = np.empty((paths, len(grid)))
    for j, t in enumerate(grid):
        sd = np.sqrt(12)*np.exp(-t/2) if normal else np.exp(1.5*t)/np.sqrt(20)
        gains[:, j] = sd*x[:, 0] - sd**2/2
        x = x @ f.T + rng.standard_normal(x.shape) @ root.T
    # Include the endpoint with gain zero, and count missed positive excursions.
    fine = np.maximum(gains.max(axis=1), 0)
    coarse = np.maximum(gains[:, ::4].max(axis=1), 0)
    assert np.all(fine >= coarse)
    shorter = grid <= 20 if normal else grid >= -10
    short = np.maximum(gains[:, shorter].max(axis=1), 0)
    assert np.all(fine >= short)
    interior = fine > 0
    argmax = grid[gains[interior].argmax(axis=1)]
    print("Normal" if normal else "Laplace", "paths", paths, "no positive gain (short, long)",
          np.count_nonzero(short == 0),
          np.count_nonzero(~interior), "median coordinate at positive gain",
          f"{np.median(argmax):.5g}", "mean gain", f"{fine.mean():.6g}",
          "mean paired improvement", f"{(fine-coarse).mean():.4g}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--simulate", action="store_true")
    args = parser.parse_args()
    for normal in (True, False):
        check(normal)
        if args.simulate:
            simulate(normal, seed=20261230 + int(normal))
