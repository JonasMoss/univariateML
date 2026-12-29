"""Check the q-Gaussian experiments in #151 using SciPy, mpmath and NumPy."""

from math import exp, expm1, log, log1p, sqrt

import mpmath as mp
import numpy as np
from scipy.integrate import quad
from scipy.special import beta, betainc, polygamma


def check(label, value, ref, tol):
    err = abs(value/ref-1)
    print(f"{label:34} {value:13.8g}   target {ref:13.8g}   relative error {err:.3g}")
    assert err < tol, label


def integral(f, left, right):
    return quad(f, left, right, epsabs=1e-12, epsrel=1e-10, limit=150)[0]


def shift_distance(m, d):
    """Integrate both nonoverlap strips and the folded overlap on [-1,1]."""
    norm = beta(.5, m+1)
    wing = betainc(1+m, 1+m, d/2)

    def overlap(v):
        # y is distance from the left endpoint of the shifted density.
        y = d*exp(v)
        log_change = (m/2)*(log1p(d/y)+log1p(-d/(2-y)))
        return (exp((1+m)*v)*(2-y)**m)*expm1(log_change)**2

    return wing+d**(m+1)*integral(overlap, -100, log(1/d-.5))/norm


def kernel(m):
    return 1/(1+m)+integral(
        lambda z: exp((1+m)*z)*expm1(m/2*log1p(exp(-z)))**2, -120, 120)


def thresholds():
    for m in (-.25, 0., .5, 1., 1.5):
        d = 1e-28
        c = 2**m/beta(.5, m+1)
        if m < 1:
            scale, target = d**(m+1), c*kernel(m)
        elif m == 1:
            scale, target = d*d*log(1/d), c/4
        else:
            scale = d*d
            target = m*m*beta(1.5, m-1)/(2*beta(.5, m+1))
        check(f"Location m={m:g}", shift_distance(m, d)/scale, target,
              .04 if m == 1 else 1e-6)

    # Evaluate the full density, with an exponent moving through one.
    log_n = 450.
    d = exp(-log_n/2)/sqrt(log_n)
    for xi in (-2, 0, 2):
        m = 1+xi/log_n
        info = 1.5*(-expm1(-xi/2)/xi if xi else .5)
        check(f"Moving shift xi={xi}", exp(log_n)*shift_distance(m, d), info/4, .04)


def seam():
    with mp.workdps(65):
        def lp(z, eta):
            q = 1/(2*abs(eta))
            base = q if eta > 0 else q+mp.mpf(".5")
            return (mp.log(abs(eta))/2-mp.log(mp.beta(mp.mpf(".5"), base))
                    -(1+eta)*mp.log1p(eta*z*z)/(2*eta))

        d = mp.mpf("1e-18")
        nodes, weights = np.polynomial.hermite_e.hermegauss(32)
        scores = np.array([float((lp(mp.mpf(x), d)-lp(mp.mpf(x), -d))/(2*d))
                           for x in nodes])
        weights /= np.sqrt(2*np.pi)
        check("Shape information at normal", weights @ scores**2, 3.5, 1e-12)
        efficient = scores-(nodes**2-1)
        check("Shape after scale projection", weights @ efficient**2, 1.5, 1e-12)

        # Fix the support and use the exact beta affinity for the smooth
        # exponent, including at the uniform end.
        for a in (1., 1.5, 2.):
            affinity = mp.beta(a+d/2, a+d/2)/mp.sqrt(mp.beta(a, a)*mp.beta(a+d, a+d))
            info = 2*polygamma(1, a)-4*polygamma(1, 2*a)
            check(f"Shape at fixed ends m={a-1:g}", float(8*(1-affinity)/d**2), info, 1e-12)


def uniform():
    # Check the joint spacing and shape scores, without running a fitter.
    rng = np.random.default_rng(151)
    a = np.empty((8192, 3))
    n = 768
    for block in np.split(a, 32):
        x = rng.uniform(size=(len(block), n))
        block[:, 0] = n*x.min(1)
        block[:, 1] = n*(1-x.max(1))
        block[:, 2] = (np.log(x*(1-x))+2).sum(1)/sqrt(n)
    check("Uniform minimum spacing", a[:, 0].mean(), 1., .04)
    check("Uniform maximum spacing", a[:, 1].mean(), 1., .04)
    check("Uniform nonpositive score", np.mean(a[:, 2] <= 0), .5, .05)
    assert abs(np.corrcoef(a.T)[0, 1]) < .05


if __name__ == "__main__":
    thresholds()
    seam()
    uniform()
