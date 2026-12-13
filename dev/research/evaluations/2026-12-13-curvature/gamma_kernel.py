"""Cross-check the gamma kernel representation. Floating-point evidence only."""
from fractions import Fraction as Q

import numpy as np
from scipy.integrate import quad_vec
from scipy.special import exp1, gammainc, gammaln

from gamma_riccati import margins, traces


def constants():
    # Rational upper bounds using e < 2.719, log 2 < .694, pi > 3.14.
    a = Q(21, 4)
    assert Q(61, 12) < a
    assert Q(2719, 1000) * (Q(43, 16)*Q(21, 50) + Q(1, 8) + Q(49, 144)) + Q(3, 4) < a
    for m, factor in [(Q(4, 7), Q(8, 5)), (1, Q(8, 5)), (1, Q(13, 10)), (2, Q(13, 10))]:
        assert (Q(3, 2) + m)*factor + Q(1, m) < a
    l = Q(694, 1000)
    pi2 = Q(314, 100)**2
    assert 2*l**3*(2*a + Q(1, 3)) + a*l**2 < pi2
    assert l**2*(2*a + Q(1, 3) - Q(19, 100)*a*a) + a/4 < (Q(1, 2) - a/64)*pi2


def kernel(a, y):
    """Integrate (1) with u = sqrt(a*t), stopping at a*t = 64."""
    def integrand(u):
        t = u*u/a
        z = -y*np.expm1(-t)
        g = np.exp(z)*exp1(z)
        j = 1 - z*g
        dj = (1 + z)*j - 1
        ddj = (1 + z)*dj + z*j
        return (2*u/a)*np.exp(-u*u)*np.array([g, -t*g, j, t*j, dj, t*dj, ddj])

    integrals, _ = quad_vec(integrand, 0., 8., epsabs=1e-13, epsrel=1e-12)
    w, wa, k, kt, dk, dkt, ddk = integrals
    m = kt/k
    theta = -dk/k
    dm = dkt/k + theta*m
    dtheta = theta**2 - ddk/k
    return w, wa, k, m, theta, dm, dtheta


def compare(a):
    y = a*np.exp(np.arange(-3., 3.01, .25))
    w, wa, k, m, theta, dm, dtheta = kernel(a, y)
    v = w[None, :]
    lam = m + w*theta - k
    slope = dm + w*dtheta
    # Rows are evaluation points, columns are pivots.
    x = np.log(y[:, None]/y)
    off = x != 0
    tw = wa[:, None] - v*k[:, None]
    mean = np.divide(tw - tw.diagonal(), v - w[:, None], where=off, out=np.zeros_like(x))
    delta = mean - (m + w*theta)
    error = k*(2*delta - slope*np.expm1(x)) + delta**2
    d = lam*(np.expm1(x) - x) - error
    # Check the zero-cell quadratic against the conditional score variance.
    _, _, first, rate, shape2, rate2, mixed = traces(a, y, 256)
    t0 = np.exp(a*np.log(y) - y - gammaln(a))/gammainc(a, y)
    mu = -w*w - wa + w*k
    for u in [-1., 0., 1.]:
        speed = w + u
        direct = shape2 - 2*speed*mixed + speed**2*rate2 - t0*(first - speed*rate)**2
        reduced = mu + 2*(k - w)*u + (a - y - 1 - t0)*u*u
        np.testing.assert_allclose(direct, reduced, atol=1e-8, rtol=1e-8)
    original = margins(a, y, 256)
    assert np.all(d[off] > 0)
    deviation = np.max(np.abs(d[off]/original[off] - 1))
    assert deviation < 1e-5
    print(f'shape {a:6g}   pairs {off.sum()}   max relative difference {deviation:.4g}')


if __name__ == '__main__':
    constants()
    for shape in [.25, 1., 3., 5.25, 8., 20.]:
        compare(shape)
