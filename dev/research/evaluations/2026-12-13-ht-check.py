"""Paired half-t likelihood checks at threshold 0, scale 1.

Use the exact free threshold (sample minimum), or fix the threshold at
truth. Shape is estimated. The lower bound nu >= 1 applies only when
the threshold is free. All comparisons use eta = 1/nu, including eta=0.

Boundary signs are inward derivatives at the restricted optimum, with
zero tolerance. The reported gains evaluate explicit trial parameters.
This is not a search for the global optimum of the shape profile.
"""
import os
for name in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import digamma, gammaln, polygamma
from scipy.stats import t, norm

SEED, REPS, SIZES = 20261213, 512, (1024, 16384)


def log_peak(eta):
    """Log density at the threshold with unit scale, normal included."""
    if eta <= .005:
        # Stirling expansion for log Gamma(z+1/2)/Gamma(z), z=1/(2 eta).
        return .5*np.log(2/np.pi)-eta/4+eta**3/24-eta**5/20
    z = .5/eta
    return np.log(2)+gammaln(z+.5)-gammaln(z)-.5*np.log(np.pi/eta)


def loglik(y2, s, eta):
    # y2 is squared distance to the proposed threshold; s = log(sigma).
    z2 = y2*np.exp(-2*s)
    penalty = z2 if eta == 0 else (1+eta)/eta*np.log1p(eta*z2)
    return y2.size*(log_peak(eta)-s)-.5*penalty.sum()


def scores(z2, eta):
    """Total scores evaluated at the generating eta and scale 1."""
    if eta == 0:
        return np.array([(z2-1).sum(), ((z2**2-2*z2-1)/4).sum()])
    v = 1/eta
    w = z2/(v+z2)
    mean_log = digamma(v/2)-digamma((v+1)/2)
    ds = (v+1)*w-1
    dv = .5*(-np.log1p(z2/v)-mean_log+(1+eta)*(w-1/(v+1)))
    return np.array([ds.sum(), -v**2*dv.sum()])


def information(eta):
    if eta == 0:
        return np.array([[2., 2.], [2., 3.5]])
    # w ~ Beta(1/2,nu/2). Use covariance of (w, log(1-w)).
    v = 1/eta
    var_w = 2*v/((v+1)**2*(v+3))
    var_log = polygamma(1, v/2)-polygamma(1, (v+1)/2)
    cross = -2/(v+1)**2
    B = np.array([[v+1, 0], [-.5*v**2*(1+eta), -.5*v**2]])
    return B@np.array([[var_w, cross], [cross, var_log]])@B.T


def verify(eta):
    dist = norm if eta == 0 else t(df=1/eta)
    x = np.array([.03, .5, 1., 1.5, 2.5])
    expected = np.log(2)*len(x)+dist.logpdf(x).sum()
    np.testing.assert_allclose(loglik(x**2, 0., eta), expected, atol=1e-12, rtol=0)
    # Fixed one-sided difference even at the boundary of the shape range.
    eps = 1e-5
    deriv = []
    for ds, de in [(eps, 0.), (0., -eps if eta == 1 else eps)]:
        f = [loglik(x**2, j*ds, eta+j*de) for j in range(3)]
        deriv.append((-3*f[0]+4*f[1]-f[2])/(2*(ds+de)))
    np.testing.assert_allclose(deriv, scores(x**2, eta), atol=1e-7, rtol=1e-7)
    # Numerical integration through the bounded half-angle y=tan(phi).
    for i, j in [(0, 0), (0, 1), (1, 1)]:
        def integrand(phi):
            y = np.tan(phi)
            w = scores(np.array([y*y]), eta)
            return w[i]*w[j]*2*dist.pdf(y)*(1+y*y)
        val, error = quad(integrand, 0., np.pi/2, epsabs=1e-9, epsrel=1e-9)
        assert error < 1e-7
        np.testing.assert_allclose(val, information(eta)[i, j], atol=1e-8, rtol=1e-8)


def boundary_score(y2, eta, free_scale):
    # Inward derivative of the actual restricted profile. Scale is either
    # held at 1 or fitted at that precise boundary.
    if not free_scale:
        z2 = y2
    elif eta == 0:
        z2 = y2/y2.mean()
    else:
        assert eta == 1
        def equation(s):
            return np.mean(y2/(np.exp(2*s)+y2))-.5
        s = brentq(equation, -20., 20., xtol=1e-13)
        assert abs(equation(s)) < 1e-12
        z2 = y2*np.exp(-2*s)
    if eta == 0:
        return .25*(z2**2-2*z2-1).sum()
    return y2.size*(np.log(2)-.5)+np.sum(z2/(1+z2)-.5*np.log1p(z2))


def check_sample(x, eta, I, free_mu, free_scale):
    n = len(x)
    shift = x.min() if free_mu else 0.
    y2 = (x-shift)**2
    threshold = n*np.exp(log_peak(eta))*shift
    Z = scores(x**2, eta)/np.sqrt(n)
    truth = loglik(x**2, 0., eta)
    boundary = eta == 0 or (free_mu and eta == 1)
    sign = -1 if free_mu and eta == 1 else 1
    pred = Z[1]-I[1, 0]*Z[0]/I[0, 0] if free_scale else Z[1]
    efficient_info = I[1, 1]-(I[1, 0]**2/I[0, 0] if free_scale else 0.)
    estimated = sign*pred
    actual = np.nan
    v = pred/efficient_info
    if boundary:
        actual = boundary_score(y2, eta, free_scale)/np.sqrt(n)
        if estimated <= 0:
            v = 0.
    s = (Z[0]-I[0, 1]*v)/I[0, 0] if free_scale else 0.

    def error(d):
        scale, shape = d/np.sqrt(n)
        if eta+shape < 0 or (free_mu and eta+shape > 1):
            return np.nan
        gain = loglik(y2, scale, eta+shape)-truth
        return abs(gain-(threshold + Z@d - .5*d@I@d))

    # A fixed inward direction and the information-projected score trial.
    return (threshold, estimated, actual,
            error(np.array([.25*free_scale, .25*sign])), error(np.array([s, v])))


def report(data, eta, n, free_mu, free_scale):
    threshold, predicted, observed, fixed, projected = np.array(data).T
    boundary = np.isfinite(observed).all()
    assert boundary or np.isnan(observed).all()
    label = ("free" if free_mu else "held")+" "+("free" if free_scale else "held")
    print(f"{eta:4.2f} {n:5} {label} ", end="")
    if boundary:
        print(f"{(predicted<=0).sum():3} {(observed<=0).sum():3} "
              f"{np.sum((observed<=0)!=(predicted<=0)):3} "
              f"{np.median(abs(predicted-observed)):.5f}", end=" ")
    else:
        print("  -   -   -       -", end=" ")
    print(f"{np.median(fixed):.5f} {np.nanmedian(projected):.5f} "
          f"{np.isnan(projected).sum():3} {threshold.mean():.4f}", flush=True)


def check_projection():
    # Outside the fitted domain, the limiting scale at the shape floor
    # differs from the generating scale. Use W0=Y^2/(nu+Y^2) as a beta
    # integration variable and solve both population and sample equations.
    nu = .5

    def integral(fun):
        value, err = quad(fun, 0, 1, weight="alg", wvar=(-.5, nu/2-1),
                          epsabs=1e-11, epsrel=1e-11)
        assert err < 1e-9
        return value

    norm_const = integral(lambda x: 1.)

    def moment(scale, k):
        def integrand(x):
            return (nu*x/(nu*x+scale**2*(1-x)))**k
        return integral(integrand)/norm_const

    target = brentq(lambda s: moment(s, 1)-.5, 1, 10)
    h = 4*(.5-moment(target, 2))
    assert target > 1 and 0 < h < .5
    print(f"nu={nu}, projected scale={target:.8f}, H={h:.8f}")
    print("n median_floor_scale median_abs_linearization_error free_hold_sign_counts")
    rng = np.random.default_rng(SEED+1)
    for n in SIZES:
        rows = []
        for _ in range(REPS):
            x = abs(rng.standard_t(nu, n))
            y2 = (x-x.min())**2
            scale = brentq(lambda s: np.mean(y2/(s*s+y2))-.5, .001, 100)
            g = (2*x*x/(target*target+x*x)-1).sum()/np.sqrt(n)
            rows.append((scale, abs(np.sqrt(n)*np.log(scale/target)-g/h),
                         boundary_score(y2/scale**2, 1., False) <= 0,
                         boundary_score(y2, 1., False) <= 0))
        s, err, free, held = np.array(rows).T
        print(n, f"{np.median(s):.6f} {np.median(err):.6f}", int(free.sum()), int(held.sum()))


if __name__ == "__main__":
    print(f"Seed {SEED}, {REPS} samples per row, paired across holds")
    print("eta n mu sigma predicted_nonpositive actual_nonpositive mismatches "
          "median_score_error median_fixed_gain_error median_projected_gain_error "
          "infeasible_projected mean_scaled_threshold")
    rng = np.random.default_rng(SEED)
    for eta in (0., 1., .25):
        verify(eta)
        I = information(eta)
        for n in SIZES:
            rows = {(m, s): [] for m in (True, False) for s in (True, False)}
            for _ in range(REPS):
                x = abs(rng.normal(size=n) if eta == 0 else rng.standard_t(1/eta, n))
                for flags, data in rows.items():
                    data.append(check_sample(x, eta, I, *flags))
            for flags, data in rows.items():
                report(data, eta, n, *flags)
    check_projection()
