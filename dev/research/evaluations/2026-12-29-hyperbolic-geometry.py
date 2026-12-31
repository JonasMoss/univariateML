"""Classical hyperbolic limit checks for #151. Requires mpmath, NumPy and SciPy."""

from math import exp, expm1, hypot, log, pi, sqrt

import mpmath as mp
import numpy as np
from scipy.integrate import quad
from scipy.special import kve


def check(label, value, target, tol):
    rel = abs(value/target-1)
    print(f"{label:35} {value:15.10g}   expected {target:15.10g}   error {rel:.3g}")
    assert rel < tol, label


def integrate(func, lower, upper):
    return quad(func, lower, upper, epsabs=2e-15, epsrel=1e-9, limit=180)[0]


def laplace():
    # Integrate the density change in log distance to the kink.
    a, b, d = 2., .5, 1e-6
    z = d*sqrt(a*a-b*b)
    c = (a*a-b*b)/(2*a)
    norm = z-log(z*kve(1, z))

    def integrand(v):
        y = d*exp(v)
        change = norm-a*d*d/(hypot(y, d)+y)
        return y*c*(exp((b-a)*y)+exp((-b-a)*y))*expm1(.5*change)**2/(2*d**3)

    check("Laplace H^2 / d^3", integrate(integrand, -40, log(40/d)), a*a*c/6, .001)


def normal():
    # Recover public parameters. Evaluate the original formula with extra
    # digits to avoid cancellation, independently of the mode chart.
    def log_density(x, m, H, r, q):
        m, H, r, q, x = map(mp.mpf, (m, H, r, q, x))
        a = mp.sqrt(q)/(H*(q-r*r))
        b = r/(H*(q-r*r))
        d = H*mp.sqrt(q-r*r)/q
        mu = m-H*r/q
        gamma = mp.sqrt(a*a-b*b)
        return (mp.log(gamma/(2*a*d*mp.besselk(1, gamma*d)))
                + b*(x-mu)-a*mp.hypot(d, x-mu))

    # Gauss-Hermite for H^2 relative to a standard normal. Adjust mode
    # and width to cancel the first two Hermite directions.
    nodes, weights = np.polynomial.hermite_e.hermegauss(64)
    with mp.workdps(60):
        eps = mp.mpf("1e-8")
        for s, k in ((1, 0), (0, 1), (-1, 1)):
            r, q = eps*s, eps*k+2*eps**2
            m, H = -3*r/2, mp.exp(-3*q/4)
            total = 0
            for x, weight in zip(nodes, weights):
                change = (log_density(x, m, H, r, q)+mp.log(2*mp.pi)/2+mp.mpf(x)**2/2)
                total += mp.mpf(weight)*mp.expm1(change/2)**2
            scaled = float(4*total/(mp.sqrt(2*mp.pi)*eps**2))
            check(f"Normal projected ({s}, {k})", scaled, 1.5*s*s+.375*k*k, 2e-6)


def gig():
    # GH rate gap c=1, inverse coefficient w=1. Conditional normalizer
    # in the original formula versus the GIG(1,2,2) density.
    t = 1e-5
    a, b, d = 1/t, 1/t-1, sqrt(2*t)
    gamma = sqrt(2/t-1)
    z = d*gamma
    log_norm = log(gamma/(2*a*d*kve(1, z)))+z
    log_face = 2-log(2*kve(1, 2))

    def expectation(g):
        return integrate(lambda y: exp(log_face-y-1/y)*g(y), 0, 65)

    mean = expectation(lambda y: .5/y**3)
    variance = expectation(lambda y: (.5/y**3-mean)**2)

    def scaled(y):
        diff = log_norm-log_face-2/(hypot(y, d)+y)+1/y
        # Difference in square roots directly for small observations.
        if diff > 100:
            return 4*exp(log_norm-y-2/(hypot(y, d)+y))/t**2
        return 4*exp(log_face-y-1/y)*(expm1(diff/2)/t)**2

    # The left mass is at most exp(log_norm-a*d)/b.
    assert exp(log_norm-a*d)/b < 1e-20*t**2
    check("GIG 8 H^2 / t^2", integrate(scaled, 0, 65), variance, .002)


def exponential():
    # Exact affinities with Exp(1) on the two adjacent faces.
    # For the Laplace side the negative mass is v/2.
    with mp.workdps(50):
        e = mp.mpf("1e-10")

        def mass(w):
            return 2*mp.sqrt(w)*mp.besselk(1, 2*mp.sqrt(w))

        smooth = (1-mass(e/2)/mp.sqrt(mass(e)))/e
        tilt = (1-mp.sqrt(1-e/2))/e
        check("Exp to GIG, H^2 / w", float(smooth), log(2)/2, 1e-6)
        check("Exp to Laplace, H^2 / t", float(tilt), .25, 1e-8)


if __name__ == "__main__":
    laplace()
    normal()
    gig()
    exponential()
