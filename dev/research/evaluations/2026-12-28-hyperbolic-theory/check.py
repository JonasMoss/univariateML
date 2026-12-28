"""Independent formula checks for 2026-12-28-hyperbolic-theory.md (#143).

Run with Python 3 and mpmath. These checks supplement the exact arguments.
"""

from fractions import Fraction as F

import mpmath as mp


mp.mp.dps = 55
sqrt, exp, log, K = mp.sqrt, mp.exp, mp.log, mp.besselk


def mean(values):
    values = tuple(values)
    return mp.fsum(values) / len(values)


def check(actual, expected, tolerance="1e-45"):
    error = abs(actual - expected)
    assert error < mp.mpf(tolerance), (actual, expected, error)


def ratio(z):
    return K(0, z) / K(1, z)


def log_density(y, a, b, d):
    gamma = sqrt(a*a - b*b)
    return log(gamma / (2*a*d*K(1, gamma*d))) - a*mp.hypot(d, y) + b*y


def likelihood(x, a, b, d, mu):
    return mean(log_density(t - mu, a, b, d) for t in x)


def scores(x, a, b, d, mu):
    gamma = sqrt(a*a - b*b)
    r = ratio(d*gamma)
    D = (2 + d*gamma*r) / gamma**2
    y = [t - mu for t in x]
    R = [mp.hypot(d, t) for t in y]
    return (a*D - 1/a - mean(R), mean(y) - b*D,
            gamma*r - a*d*mean(1/t for t in R),
            a*mean(t/u for t, u in zip(y, R)) - b)


def interior():
    x = (-3, 0, 1, 1, 6)
    args = tuple(map(mp.mpf, ("1.45", "-0.6", "0.75", "1.5")))
    a, b, d, mu = args
    gamma = sqrt(a*a - b*b)
    integral = mp.quad(lambda y: exp(-a*mp.hypot(d, y) + b*y),
                       [-mp.inf, 0, mp.inf])
    check(integral, 2*a*d*K(1, gamma*d) / gamma)
    for j, score in enumerate(scores(x, *args)):
        def varied(t):
            return likelihood(x, *args[:j], t, *args[j+1:])
        check(mp.diff(varied, args[j]), score)

    A = mean(mp.hypot(d, t - mu) for t in x)
    B = mean(x) - mu

    def shape_residual(u):
        rho = B/(A + 1/u)
        s = sqrt(1 - rho*rho)
        z = u*d*s
        return u*(A - rho*B - d*s) - 1 + z*(1 - ratio(z))

    lo, hi = 1/(2*A), 1/(A - mp.hypot(d, B))
    assert shape_residual(lo) < 0 < shape_residual(hi)
    alpha = mp.findroot(shape_residual, (lo, hi))
    beta = alpha*B/(A + 1/alpha)
    for score in scores(x, alpha, beta, d, mu)[:2]:
        check(score, 0)
    print("Conditional shapes", mp.nstr((alpha, beta), 14))


def conditional_references():
    """Generate the reference coefficients in hyperbolic/test.cpp."""
    with mp.workdps(60):
        x = tuple(map(mp.mpf, ("-3", "-1", "0", ".25", "1", "2", "6")))
        d, a, b, m = map(mp.mpf, ("1.3", "2", ".5", ".25"))

        def f(alpha=a, beta=b, mu=m):
            return scores(x, alpha, beta, d, mu)

        pair = mp.findroot(lambda u, v: f(u, v)[:2], (.55, .1))
        alpha = mp.findroot(lambda u: f(alpha=u)[0], (.8, 1))
        beta = mp.findroot(lambda v: f(beta=v)[1], .5)
        mu = mp.findroot(lambda w: f(mu=w)[3], 0)
        symmetric = mp.findroot(lambda u, w: f(u, 0, w)[::3], (.55, .25))
        for residual in (*f(*pair)[:2], f(alpha=alpha)[0], f(beta=beta)[1],
                         f(mu=mu)[3], *f(symmetric[0], 0, symmetric[1])[::3]):
            check(residual, 0)
        print("Conditional test references",
              mp.nstr((*pair, alpha, beta, mu, *symmetric), 18))


def limits():
    # Normal expansion, including the nonzero empirical skew term.
    x = (-1, -1, 0, 3)
    sd = sqrt(mean((t - mean(x))**2 for t in x))
    k3, k4 = (mean(((t - mean(x))/sd)**k for t in x) for k in (3, 4))
    z, rho = mp.mpf("1e18"), mp.mpf("0.625")
    v, s = sqrt(1 + z)/sd, sqrt(1 - rho*rho)
    m = mean(x) - 3*rho*sd/(2*sqrt(z))
    a = v/(s*s)
    ell = likelihood(x, a, a*rho, z*s/v, m - z*rho/v)
    normal = -log(2*mp.pi*sd*sd)/2 - mp.mpf("0.5")
    check(z*(ell - normal - rho*k3/(2*sqrt(z))),
          (k4 - 3 + (9 - 5*k4)*rho*rho)/8, "1e-7")

    # The path z/s -> c penalizes each observation tied at the endpoint by c.
    for c in (0, 2):
        z = mp.mpf("1e-16")
        s = z/c if c else sqrt(z)
        a = 2/(s*s)
        b = a*sqrt(1 - s*s)
        check(log_density(0, a, b, z*s/2), -c, "2e-8")
        check(log_density(1, a, b, z*s/2), -1, "1e-14")

    # Equal-radius normal winner at held beta, mu.
    c, b = 2, mp.mpf("0.4")
    H = 2*c*c/(1 + mp.hypot(1, 2*b*c))
    bound = -log(2*mp.pi*H)/2 - c*c/(2*H) - b*b*H/2
    for a in map(mp.mpf, ("1", "10", "1e12")):
        ell = likelihood((-c, c), a, b, H*a, 0)
        assert ell < bound
    check(ell, bound, "1e-10")


def side():
    y = tuple(map(mp.mpf, ("0.25", "1", "2")))
    U, C = mean(y), mean(1/t for t in y)
    z = mp.findroot(lambda t: ratio(t)**2 + 2*ratio(t)/t - U*C, (1, 2))
    v = (1 + sqrt(1 + z*z*U*C)) / U
    p, c = v/2, z*z/v

    def gig(rate, shape):
        return log(rate/(2*shape*K(1, shape))) - (rate*U + shape**2*C/rate)/2

    check(mp.diff(lambda t: gig(t, z), v), 0)
    check(mp.diff(lambda t: gig(v, t), z), 0)
    u = mp.mpf("1e-16")
    ell = likelihood(y, 1/u, 1/u - p, sqrt(c*u), 0)
    derivative = (c*c*mean(t**-3 for t in y) - v*(2 + z*ratio(z)))/8
    check((ell - gig(v, z))/u, derivative, "1e-13")
    print("GIG side", mp.nstr((v, z, derivative), 14))


def witness():
    # Rational arithmetic for the knot, radius and variance inequalities.
    x = tuple(map(F, ("0.24", "0.72", "1.2", "17.2")))
    counts = (24, 24, 51, 1)
    upper = tuple(map(F, ("1.0284", "1.2323", "1.5621", "17.2291")))
    assert all(u*u > 1 + t*t for u, t in zip(upper, x))
    assert sum(n*u for n, u in zip(counts, upper))/100 < F("1.512")
    for knot in x[:3]:
        assert sum(n*max(t, knot) for n, t in zip(counts, x))/100 == 1 + knot*knot/4
    assert sum(n*t*t for n, t in zip(counts, x))/100 == F("3.83104")
    assert (F("1.25")*(1 + F("0.36") + F("0.36")**2/2))**2 > F(22, 7)

    a = mp.mpf("1.25")
    value = mp.fsum(n*log_density(mp.mpf(t.numerator)/t.denominator, a, 0, 1)
                    for t, n in zip(x, counts))/100
    gap = value + 1 + log(2)
    assert gap > mp.mpf("0.02")
    print("Witness log likelihood margin per observation", mp.nstr(gap, 14))


if __name__ == "__main__":
    interior()
    conditional_references()
    limits()
    side()
    witness()
