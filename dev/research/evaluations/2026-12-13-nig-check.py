"""Paired NIG boundary log likelihood diagnostics. Requires NumPy and SciPy.

At normal and inverse Gaussian truth the reference is the quadratic
expansion with the actual sample score. At Levy and skew Cauchy truth
the tail statistic is retained in the reference. Cauchy uses a coupled
finite Poisson series. These are local contrasts, not global fit checks.
"""
import os
from math import exp, log, pi, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.integrate import quad_vec
from scipy.optimize import brentq
from scipy.special import k0e, k1e
from scipy.stats import norminvgauss

SEED, REPS = 20261213, 128
SIZES = (1024, 16384)
TERMS = 65536


def density(x, alpha, beta, delta, mu, gap=None):
    """Direct NIG log density. Preserve the small right tail rate separately."""
    y = x-mu
    q = np.hypot(delta, y)
    t = alpha-beta if gap is None else gap
    gamma = sqrt(t*(alpha+beta))
    # q-y = delta^2/(q+y) on the long positive tail.
    qm = np.where(y >= 0, delta**2/(q+abs(y)), q-y)
    return (log(alpha*delta/pi) - np.log(q) + np.log(k1e(alpha*q))
            + delta*gamma - alpha*qm - t*y)


def normal(x):
    n = len(x)
    direction = np.array([.4, -.25, .4, .6])
    mean, logs, a, b = direction/sqrt(n)
    s, total = exp(logs), a*a+b
    ll = density(x, sqrt(total)/(b*s), a/(b*s), s*sqrt(b)/total,
                 mean-s*a/total)
    gain = (ll + .5*(log(2*pi)+x*x)).sum()
    scores = np.array([x, x*x-1, (x**3-3*x)/2, (x**4-6*x*x+3)/8])
    info = np.array([1., 2., 1.5, .375])
    return gain - direction @ scores.sum(axis=1)/sqrt(n) + .5*info @ direction**2


def ig_score(y, levy):
    # h=1, m=r=0, t=0 or 1/2. Order h,m,r and (at IG only) t.
    v = 1/y
    score = [.5-.5*v, 1.5*v-.5*v*v, .375*v-.75*v*v+.125*v**3]
    if not levy:
        score = [score[0]+.5, score[1]+.5, score[2]-.125, 1-y]
    return np.array(score)


def information(levy):
    # Integrate the score outer product on the inverse square root scale.
    def integrand(z):
        score = ig_score(1/z**2, levy)
        exponent = -z*z/2 if levy else -.5*(z-1/z)**2
        return sqrt(2/pi)*exp(exponent)*np.outer(score, score)
    value, error = quad_vec(integrand, 0, np.inf, epsrel=1e-12)
    assert error < 1e-9 and np.linalg.eigvalsh(value)[0] > 0
    return value


def inverse_gaussian(y, levy, info):
    n = len(y)
    direction = np.array([.5, .2, .1] if levy else [.5, .2, .1, .4])
    h, m, r = direction[:3]/sqrt(n)
    h += 1
    if levy:
        mean = y.mean()-m
        q = np.hypot(mean, sqrt(h*r))
        t = h/(q*(q+mean))  # exact tilt optimum
        tail = .5/(y.sum()/n**2)
    else:
        t, tail = .5+direction[3]/sqrt(n), 0.
    ll = density(y, 1/r, 1/r-t, sqrt(h*r), m, t)
    truth = -.5*log(2*pi)-1.5*np.log(y)-.5/y
    if not levy:
        truth += 1-.5*y
    gain = (ll-truth).sum()
    ref = direction @ ig_score(y, levy).sum(axis=1)/sqrt(n)
    return gain - (ref - .5*direction @ info @ direction + tail)


def skew_cauchy(x):
    # beta=delta=1, mu=0. Use a fixed n^2*(alpha-beta)=1/2.
    n = len(x)
    t = .5/n**2
    gain = (density(x, 1+t, 1, 1, 0, t)-density(x, 1, 1, 1, 0)).sum()
    return gain - (1-.5*x.sum()/n**2)


def bessel_loss(z):
    return (np.log(z*k1e(z))-z).sum()


def optimum(q, h):
    # q_i=hypot(1,x_i)/n or absolute Poisson marks. The profile derivative
    # is strictly decreasing. In a truncated series a root need not exist.
    def score(t):
        z = t*q
        return h - (q*(k0e(z)/k1e(z))).sum()
    assert q.sum() > h, "truncation too short for this draw"
    hi = 1.
    while score(hi) > 0:
        hi *= 2
    return brentq(score, 1e-14, hi, xtol=1e-12, rtol=1e-12)


def cauchy(x):
    # Profile beta and alpha at fixed delta=1, mu=0.
    n = len(x)
    mean = x.mean()
    h = np.hypot(1, mean)
    q = np.hypot(1, x)/n
    t = optimum(q, h)
    b = mean/h
    gap = 1/(h*(h+mean)) if mean > 0 else 1-b
    gain = (density(x, t/n, t*b/n, 1, 0, t*gap/n) + log(pi)+np.log1p(x*x)).sum()
    np.testing.assert_allclose(gain, t*h+bessel_loss(t*q), atol=1e-9, rtol=1e-11)
    return np.array([gain, t])


def poisson(x):
    h = np.hypot(1, x.sum())
    t = optimum(abs(x), h)
    return np.array([t*h+bessel_loss(t*abs(x)), t])


if __name__ == "__main__":
    sample = np.linspace(-3, 3, 35)
    np.testing.assert_allclose(density(sample, 2, .7, 1.5, .2),
        norminvgauss.logpdf(sample, 3, 1.05, loc=.2, scale=1.5),
        atol=1e-13, rtol=1e-13)
    info = [information(levy) for levy in (False, True)]
    rng = np.random.default_rng(SEED)
    errors = {n: [] for n in SIZES}
    cutoff = []
    for _ in range(REPS):
        size = max(SIZES)
        normal_x = rng.normal(size=size)
        ig = rng.wald(1, 1, size=size)
        levy = 1/rng.normal(size=size)**2
        side = levy+np.sqrt(levy)*rng.normal(size=size)
        # Order the absolute Cauchy values from largest to smallest.
        marks = rng.exponential(size=TERMS).cumsum()
        signs = rng.choice([-1., 1.], size=TERMS)
        points = 2*signs/(pi*marks)
        reference = poisson(points)
        cutoff.append(abs(reference-poisson(points[:TERMS//4])))
        for n in SIZES:
            x = signs[:n]/np.tan(.5*pi*marks[:n]/marks[n])
            errors[n].append([normal(normal_x[:n]),
                              inverse_gaussian(ig[:n], False, info[0]),
                              inverse_gaussian(levy[:n], True, info[1]),
                              skew_cauchy(side[:n]), *(cauchy(x)-reference)])
    print(f"seed {SEED}, {REPS} paired samples, {TERMS} Cauchy arrivals")
    print("n abs_error normal IG Levy skew_Cauchy Cauchy_gain Cauchy_t")
    for n, rows in errors.items():
        assert np.isfinite(rows).all()
        for p in (.5, .9):
            print(n, p, *(f"{v:.7f}" for v in np.quantile(np.abs(rows), p, axis=0)))
    print(f"Cauchy reference median absolute change from {TERMS//4} arrivals "
          f"(gain, t) {np.median(cutoff, axis=0)}")
