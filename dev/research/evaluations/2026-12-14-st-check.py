"""Paired skew-t likelihood checks. NumPy and SciPy, one thread.

At alpha=0 use centered skew-normal coordinates with cubic slant.
At alpha=2 use xi, log omega, alpha and inverse df. Numerical restricted
roots are local checks and do not certify global fit or selection.
"""
import os
from math import exp, log, pi, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.integrate import quad_vec
from scipy.optimize import root
from scipy.special import log_ndtr, stdtr, betaln

SEED, REPS = 20261214, 128
SIZES = (1024, 16384)
B = sqrt(2/pi)
K = B*(2*B*B-1)
C = .5*log(2*pi)


def natural(m, v, u, t):
    delta = np.cbrt(u)
    omega = exp(v-t)/sqrt(1-(B*delta)**2)
    return m-B*delta*omega, omega, delta/sqrt(1-delta**2)


def log_density(x, xi, omega, a, t):
    z = (x-xi)/omega
    if t == 0:
        return log(2/omega)-C-z*z/2+log_ndtr(a*z)
    nu = 1/t
    w = a*z*np.sqrt((1+t)/(1+t*z*z))
    return (log(2/omega)-.5*log(nu)-betaln(.5, nu/2)
            -(nu+1)/2*np.log1p(t*z*z)+np.log(stdtr(nu+1, w)))


def scores(x, a):
    w = a*x
    mills = np.exp(-C-.5*w*w-log_ndtr(w))
    loc = x-a*mills
    df = (x**4-2*x*x-1+w*mills*(1-2*x*x-w*w))/4
    return np.array([loc, x*loc-1, x*mills, df])


def info_at_two():
    def integrand(x):
        s = scores(x, 2.)
        return exp(log_density(x, 0, 1, 2, 0))*np.outer(s, s)
    info, err = quad_vec(integrand, -np.inf, np.inf, epsrel=1e-11)
    assert err < 1e-9 and np.linalg.eigvalsh(info).min() > 0
    return info


def restricted(x, a):
    # Solve SN nuisance score near the generating parameter. At symmetry
    # use mean, log SD and delta^3 to avoid the spurious normal root.
    if a:
        start = [0., 0., a]
    else:
        z = (x-x.mean())/x.std()
        h = np.clip((z**3).mean()/K, -1., 1.)
        start = [x.mean(), log(x.std()), h/(1+B*B*abs(h)**(2/3))**1.5]

    def params(v):
        return (v[0], exp(v[1]), v[2]) if a else natural(*v, 0.)

    def gradient(v):
        xi, scale, alpha = params(v)
        s = scores((x-xi)/scale, alpha).mean(axis=1)
        if a:
            return s[:3]
        d = np.cbrt(v[2])
        denom = 1-(B*d)**2
        third = (-B*s[0]/denom + B*B*d*s[1]/denom
                 + s[2]/(1-d*d)**1.5)/(3*d*d)
        return [s[0]/scale, s[1], third]

    sol = root(gradient, start, tol=1e-9)
    assert np.max(abs(sol.fun)) < 1e-7
    # Check local negative curvature in physical coordinates (xi, log
    # scale, alpha) by differentiating the exact restricted score.
    xi, scale, alpha = params(sol.x)
    z = (x-xi)/scale
    ratio = np.exp(-C-.5*(alpha*z)**2-log_ndtr(alpha*z))
    dr = -ratio*(alpha*z+ratio)
    loc = z-alpha*ratio
    slope = 1-alpha**2*dr
    cross = -ratio-alpha*z*dr
    h11 = -slope.mean()/scale**2
    h12 = -(loc+z*slope).mean()/scale
    h13 = cross.mean()/scale
    h22 = -(z*loc+z*z*slope).mean()
    h23 = (z*cross).mean()
    h33 = (z*z*dr).mean()
    hessian = [[h11,h12,h13], [h12,h22,h23], [h13,h23,h33]]
    assert np.linalg.eigvalsh(hessian)[-1] < 0
    assert (log_density(x, xi, scale, alpha, 0)
            - log_density(x, 0., 1., a, 0.)).sum() >= -1e-8
    return scores((x-xi)/scale, alpha)[3].sum()


def check(x, a, info):
    n = len(x)
    v = np.array([.3, -.2, .6 if a else 1., .4])
    c, d, u, t = v/sqrt(n)
    if a:
        trial = c, exp(d), a+u
        s = scores(x, a)
    else:
        trial = natural(c, d, u, t)
        h2 = x*x-1
        s = np.array([x, h2, K*(x**3-3*x)/6, (x**4-6*x*x+3)/4])
    gain = (log_density(x, *trial, t)-log_density(x, 0., 1., a, 0.)).sum()
    z = s.sum(axis=1)/sqrt(n)
    approx = v@z-.5*v@info@v
    efficient = z[3]-info[3, :3]@np.linalg.solve(info[:3, :3], z[:3])
    inward = restricted(x, a)
    if a:
        predictor = corrected = efficient
    else:
        y = (x-x.mean())/x.std()
        predictor = ((y**4).mean()-3)*sqrt(n)/4
        d0 = np.cbrt(sqrt(n)*(y**3).mean()/K)
        corrected = predictor-n**(-1/6)*2*(pi-3)*B**4*d0**4/4
    return (abs(gain-approx), inward > 0, efficient > 0, predictor > 0,
            corrected > 0, abs(inward/sqrt(n)-predictor), abs(inward/sqrt(n)-corrected))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    info = info_at_two()
    print(f"seed {SEED}, {REPS} paired draws")
    print("alpha n median_abs_error p90_abs_error positive_SN_score "
          "positive_efficient_score mismatch kurtosis_mismatch corrected_mismatch median_raw median_corrected")
    results = {(a, n): [] for a in (0, 2) for n in SIZES}
    for _ in range(REPS):
        z, w = rng.normal(size=(2, max(SIZES)))
        for a, sample, matrix in ((0, z, np.diag([1., 2., K*K/6, 1.5])),
                                  (2, (2*abs(w)+z)/sqrt(5), info)):
            for n in SIZES:
                results[a, n].append(check(sample[:n], a, matrix))
    for (a, n), rows in results.items():
        assert np.isfinite(rows).all()
        err, sn, oracle, kurt, adjusted, raw, corr = np.array(rows).T
        print(a, n, *np.round(np.quantile(err, [.5, .9]), 6), int(sn.sum()),
              int(oracle.sum()), int((sn != oracle).sum()),
              int((sn != kurt).sum()) if not a else "-",
              int((sn != adjusted).sum()) if not a else "-",
              *np.round([np.median(raw), np.median(corr)], 6))
