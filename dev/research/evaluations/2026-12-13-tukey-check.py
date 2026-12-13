"""Paired Tukey location diagnostics at mu=0, sigma=1. NumPy and SciPy.

The two Poisson series use a common rank cutoff on opposite sides. A finite
cutoff omits random tails. The finite likelihood uses spline interpolation of
the quantile parametrization, checked at intervening probabilities. Neither
approximation certifies an exact likelihood optimizer.
"""
import os

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.interpolate import CubicSpline
from scipy.optimize import brentq

SEED, REPS, TERMS = 20261213, 512, 32768
SIZES = (1024, 8192)


def distance(u, lam):
    return (u**lam - np.expm1(lam*np.log1p(-u)))/lam


def at_quantile(u, lam):
    a = lam-1
    d = u**a + (1-u)**a
    return -np.log1p(u**a + np.expm1(a*np.log1p(-u))), a*(u**(a-1) - (1-u)**(a-1))/d**2


def table(lam):
    # Tabulate the location score for lam<1 and log density otherwise.
    u = np.geomspace(1e-32, .501, 65537)
    values = at_quantile(u, lam)[int(lam < 1)]
    spline = CubicSpline(np.log(distance(u[::2], lam)), values[::2],
                         extrapolate=False)
    np.testing.assert_allclose(spline(np.log(distance(u[1::2], lam))),
                               values[1::2], rtol=1e-10, atol=1e-11)
    error = abs(spline(np.log(distance(u[1::2], lam))) - values[1::2])
    if lam < 1:
        error /= np.maximum(1, abs(values[1::2]))
    print(f"{lam:.2f} max midpoint error (score scaled by max(1,|score|), "
          f"log density absolute) {error.max():.3g}")
    return spline


def poisson_root(left, right):
    # Location in lambda n^lambda units. Pair equal ranks before summing.
    def score(h):
        return (1/(right+h) - 1/(left-h)).sum()
    return brentq(score, -right[0]*(1-1e-10), left[0]*(1-1e-10))


def poisson_difference(left, right, a):
    # Subtract the first arrivals. Their two contact terms cancel.
    width = left[0]+right[0]
    def increment(arrival):
        x = arrival[1:] - arrival[0]
        return x**a * np.expm1(a*np.log1p(width/x))
    return (increment(left)-increment(right)).sum()


def finite(u, lam, spline):
    # u has two rows of inward probabilities, each sorted from its edge.
    y = distance(u, lam)
    l, r = y[:, 0]
    side = np.array([[1.], [-1.]])
    if lam < 1:
        def score(h):
            x = y - side*h
            near = np.minimum(x, 2/lam-x)
            return (side*np.sign(1/lam-x)*spline(np.log(near))).sum()
        return lam*u.size**lam * brentq(score, -r*(1-1e-10), l*(1-1e-10),
                                     xtol=1e-15)

    def likelihood(h):
        x = y - side*h
        near = np.minimum(x, 2/lam-x)
        assert near.min() == 0
        return spline(np.log(near[near > 0])).sum()  # log density 0 at contact

    delta = likelihood(l) - likelihood(-r)
    if lam < 1.5:
        return u.size**(lam-1)*delta
    norm = np.sqrt(u.size*(np.log(u.size) if lam == 1.5 else 1))
    score = (side*at_quantile(u, lam)[1]).sum()
    return delta/((l+r)*norm), score/norm


def check(lam):
    rng = np.random.default_rng(SEED)
    spline = table(lam)
    tails = []
    results = {n: [] for n in SIZES}
    for _ in range(REPS):
        arrivals = rng.exponential(size=(2, TERMS)).cumsum(axis=1)
        middle = rng.exponential()
        if lam < 1:
            x = arrivals**lam
            reference = poisson_root(*x)
            tails.append(abs(reference-poisson_root(*x[:, :TERMS//4])))
        elif lam < 1.5:
            reference = poisson_difference(*arrivals, lam-1)
            tails.append(abs(reference-poisson_difference(*arrivals[:, :TERMS//4], lam-1)))
        for n in SIZES:
            ends = arrivals[:, :n//2]
            u = ends/(ends[:, -1].sum() + middle)  # n+1 exponential spacings
            estimate = finite(u, lam, spline)
            if lam >= 1.5:
                estimate, reference = estimate
            results[n].append((estimate, reference))
    if tails:
        print(f"Median absolute change at {TERMS//4} vs {TERMS} arrivals "
              f"{np.median(tails):.5f}")
    if lam >= 1.5:
        variance = (0.5 if lam == 1.5 else
                    2*quad(lambda u: at_quantile(u, lam)[1]**2, 0, .5)[0])
        print(f"Gaussian target SD {np.sqrt(variance):.5f}")
    for n, pairs in results.items():
        v, ref = np.array(pairs).T
        assert np.isfinite(v+ref).all()
        print(f"{lam:.2f} {n:5d} {(v>0).sum():4d} {(v*ref<0).sum():4d} "
              f"{np.median(abs(v-ref)):.5f} {np.std(v, ddof=1):.5f}", flush=True)


if __name__ == "__main__":
    print(f"seed {SEED}, {REPS} pairs per row, {TERMS} arrivals per edge")
    print("lambda n positive sign_mismatch median_abs_error empirical_SD")
    for shape in (.75, 1.25, 1.5, 1.75):
        check(shape)
