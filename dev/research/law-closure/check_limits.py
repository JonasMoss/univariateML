"""Deterministic examples for the law closure notes. Requires NumPy and SciPy."""

from math import exp, expm1, log, pi, sqrt

import numpy as np
from scipy.integrate import quad
from scipy.optimize import minimize_scalar
from scipy.special import betaln, gammaln, kve, log_ndtr


def pig_mass(count, shape, reciprocal):
    # Direct Poisson mixing integral on the log intensity axis.
    def integrand(t):
        x = exp(t)
        return exp(count*t - x - gammaln(count+1)
                   + (log(shape/(2*pi)) - t)/2
                   - shape*(1-reciprocal*x)**2/(2*x))

    return quad(integrand, -32, 32, epsabs=1e-14, epsrel=1e-12)[0]


def log_poisson_levy(y, shape):
    # Independent closed form from the integral representation of Bessel K.
    z = sqrt(2*shape)
    return (log(2) + log(shape/(2*pi))/2 - gammaln(y+1)
            + (y-0.5)*log(shape/2)/2 + log(kve(y-0.5, z)) - z)


def check_mixing():
    errors = []
    for shape in (0.3, 1, 4):
        for s in (0, 0.05, 0.45):
            c = 1 + shape*s*s/2
            for y in (0, 1, 2, 5, 12):
                predicted = shape*s - y*log(c) + log_poisson_levy(y, shape*c)
                errors.append(abs(predicted-log(pig_mass(y, shape, s))))
    print(f"Poisson mixture identity, maximum log error {max(errors):.3g}")
    assert max(errors) < 1e-10


def check_paths():
    # Each column is a discrepancy from an independently specified limit.
    grid = np.linspace(-6, 6, 501)
    errors = []
    for n in (16, 128, 1024):
        # Pareto III quantiles, on a fixed central range of logistic quantiles.
        logistic = np.max(abs(n*np.expm1(grid/n)-grid))
        # Fatigue, diverging shape n and scale 1/n^2, coupled by normal Z.
        fatigue = np.max(abs((np.hypot(1/n, grid/2)+grid/2)**2
                             - np.maximum(grid, 0)**2))
        # Genbeta with p=q=1/n, a=n. Limit half atom at 1, half uniform.
        mixed = max(abs(exp(betaln((1+k)/n, 1/n)-betaln(1/n, 1/n))
                        - (1+1/(1+k))/2) for k in (1, 2, 7))
        # Laplace transform of the Poisson-Levy total divided by n^2.
        stable = max(abs(exp(-n*sqrt(-2*expm1(-t/n**2))) - exp(-sqrt(2*t)))
                     for t in (0.1, 1, 4))
        errors.append((logistic, fatigue, mixed, stable))
    print("Pareto III, fatigue, genbeta moments, scaled count transform")
    print(np.asarray(errors))
    assert np.all(np.diff(errors, axis=0) < 0)
    # Expected orders are 1/n for the quantile and 1/n^2 for the rest.
    for n, row in zip((16, 128, 1024), errors):
        assert np.all(np.array(row) * [n, n*n, n*n, n*n] < [24, 2.01, 7, 0.2])


def check_smoothing():
    # Deterministic exponential quantiles with rate one and endpoint zero.
    # For v<=1 the omitted depths exceed 48.5 and increase by at least
    # one each, so their total log-CDF penalty is below double precision.
    ratios = []
    for n in (100, 10**4, 10**8, 10**16):
        y = -n*np.log1p(-(np.arange(48)+0.5)/n)

        def gain(v):
            return v*v/(2*n) + log_ndtr(y/v-v/n).sum()

        opt = minimize_scalar(lambda v: -gain(v), bounds=(1e-6, 1),
                              method="bounded", options={"xatol": 1e-12})
        assert opt.success and gain(opt.x) > 0
        ratios.append((opt.x*sqrt(2*log(n))/y[0],
                       gain(opt.x)*4*n*log(n)/y[0]**2))
    print("Held EMG endpoint, ratios to leading width and gain")
    print(np.asarray(ratios))
    assert np.all(np.diff(ratios, axis=0) > 0)
    assert np.all(np.abs(np.array(ratios[-1])-1) < 0.2)


if __name__ == "__main__":
    check_mixing()
    check_paths()
    check_smoothing()
