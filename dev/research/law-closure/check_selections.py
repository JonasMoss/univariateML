"""Deterministic probes of the likelihood comparisons in the 22-case review."""

from math import atan, exp, log, pi, sqrt

import mpmath as mp
import numpy as np
from scipy.integrate import quad
from scipy.optimize import minimize_scalar, root
from scipy.special import gammaln, logsumexp, ndtr


def check_skew_student():
    # Direct skew-t density using the incomplete beta integral. Isolate both
    # the even leading term and the smaller, sign-resolving odd term.
    b = mp.sqrt(2/mp.pi)
    c = b**2/2
    k = b*(2*b**2-1)
    m, a = mp.mpf("0.4"), mp.mpf("0.7")
    eps = mp.mpf("0.0001")
    df = 1/(eps**2*a)

    def log_ratio(y, d):
        delta = eps*d
        z = y-eps**2*m+b*delta
        alpha = delta/mp.sqrt(1-delta**2)
        v = alpha*z*mp.sqrt((df+1)/(df+z**2))
        u = v**2/(v**2+df+1)
        factor = 1 + mp.sign(v)*mp.betainc(mp.mpf("0.5"), (df+1)/2,
                                             0, u, regularized=True)
        return (mp.log(factor) + mp.loggamma((df+1)/2) - mp.loggamma(df/2)
                - mp.log(df/2)/2 - (df+1)/2*mp.log1p(z**2/df) + y**2/2)

    errors = []
    for y in map(mp.mpf, ("-2.3", "0.35", "1.7")):
        for d in map(mp.mpf, ("0.1", "0.5", "1.3")):
            even = m*y + (a-c*d**2)*(y**2-1) + a/4*(y**4-6*y**2+3)
            odd = k*d**3/6*(y**3-3*y) + b*a*d*(y**3/2-3*y/4)
            plus, minus = log_ratio(y, d), log_ratio(y, -d)
            errors.extend([abs((plus+minus)/(2*eps**2)-even),
                           abs((plus-minus)/(2*eps**3)-odd)])
    # Integrate the inward score event over the second Hermite statistic.
    prob = quad(lambda z: ndtr(-2*max(z, 0)/sqrt(3))*exp(-z*z/2)/sqrt(2*pi),
                -np.inf, np.inf, epsabs=1e-13)[0]
    print(f"Skew-t coefficient error {float(max(errors)):.3g}, face probability {prob:.10f}")
    assert max(errors) < 1e-6
    assert abs(prob - (0.25+atan(sqrt(3)/2)/(2*pi))) < 1e-12


def check_gb2():
    errors = []
    for p in map(mp.mpf, ("0.1", "1", "2.5", "23.7")):
        # Direct log likelihood in the log-excess model (rate one).
        y = list(map(mp.mpf, ("0", "0.06", "0.45", "1.2", "2.3")))
        n, d, u = len(y), mp.mpf("0.7"), mp.mpf("1.3")
        t = u/n
        raw = mp.fsum(-mp.log(t*mp.beta(p,t)) + p*(x-d/n)/t
                      - (p+t)*mp.log1p(mp.exp((x-d/n)/t)) for x in y)
        correction = n*(mp.loggamma(p+t)-mp.loggamma(p)-mp.loggamma(1+t))
        gain = d+correction-(p+t)*mp.fsum(mp.log1p(mp.exp((d-n*x)/u)) for x in y)
        errors.append(abs(raw+sum(y)-gain))
        # One-sided derivative relative to the transformed gamma density.
        r, z = mp.mpf("1e-14"), mp.mpf("1.75")
        q = 1/r
        delta = (-mp.log(mp.beta(p,q)) - p*mp.log(q) + mp.loggamma(p)
                 - (p+q)*mp.log1p(r*z) + z)
        errors.append(abs(delta/r - (p*(p-1)/2-p*z+z*z/2)))
    print(f"GB2 log gain and gamma score maximum error {float(max(errors)):.3g}")
    assert max(errors) < 1e-9


def check_uniform():
    # Half-GED with fixed SD, join at opposite extreme. The two samples
    # share the same endpoints. Reversing the second gaps reverses selection.
    n = 800
    sample = np.linspace(0.6/n, 1-0.9/n, n)
    sample[1] = sample[0]+0.24/n
    sample[-2] = sample[-1]-1.6/n

    def half_gain(xs):
        gaps = xs-xs[0]

        def loss(t):
            r = mp.mpf(float(t))/n
            mean = mp.gamma(1+2*r)/(2*mp.gamma(1+r))
            second = mp.gamma(1+3*r)/(3*mp.gamma(1+r))
            width = 1/mp.sqrt(12*(second-mean**2))
            log_norm = mp.log(width*mp.gamma(1+r))
            return float(n*log_norm)+np.sum((gaps/float(width))**(n/t))

        fit = minimize_scalar(loss, bounds=(0.015, 0.6), method="bounded",
                              options={"xatol": 1e-12})
        assert fit.success and fit.fun < 0
        return -fit.fun

    right = half_gain(sample)
    left = half_gain(1-sample[::-1])
    print(f"SGED right and left half gains {right:.10g}, {left:.10g}")
    assert right > left > 0


def cmb_profile(m, size, held):
    # Deterministic dyadic geometric sample with n=2^m, M=m.
    counts = np.r_[2.0**np.arange(m-1, -1, -1), 1, np.zeros(size-m)]
    x = np.arange(size+1)
    log_choose = gammaln(size+1)-gammaln(x+1)-gammaln(size-x+1)
    design = log_choose[:, None] if held else np.column_stack((log_choose, x))
    base = -log(2)*x
    freq = counts/counts.sum()

    def score(v):
        a = base+design@v
        return (freq-np.exp(a-logsumexp(a)))@design

    fit = root(score, np.zeros(design.shape[1]))
    assert np.max(abs(score(fit.x))) < 1e-10
    a = base+design@fit.x
    return counts@(a-base+log(2)-logsumexp(a))


def check_cmb():
    for held in (False, True):
        gaps = [cmb_profile(m, m, held)-cmb_profile(m, m+1, held)
                for m in (8, 14, 20)]
        print(f"CMB cutoff gains, held odds {held}", np.round(gaps, 7))
        assert min(gaps) > 0 and abs(gaps[-1]-0.25) < 1e-3

    # Differentiate the normalized CMB masses in 1/D at a CMP truth.
    nu, rate, size = mp.mpf("1.3"), mp.mpf("2.4"), 10**9
    cmp = [rate**x/mp.factorial(x)**nu for x in range(80)]
    cmb = [(rate/size**nu)**x*mp.binomial(size, x)**nu for x in range(80)]
    norm0, norm1 = sum(cmp), sum(cmb)
    center = sum(w*x*(x-1)/2 for x, w in enumerate(cmp))/norm0
    errors = [abs(size*mp.log(cmb[x]*norm0/(cmp[x]*norm1))
                  + nu*(x*(x-1)/2-center)) for x in range(8)]
    print(f"CMB inverse-size score error {float(max(errors)):.3g}")
    assert max(errors) < 1e-6


if __name__ == "__main__":
    with mp.workdps(55):
        check_skew_student()
        check_gb2()
        check_uniform()
        check_cmb()
