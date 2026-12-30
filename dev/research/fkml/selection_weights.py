"""Numerical checks of the written FKML one-contact weights in selection.md.

Requires mpmath. The calculations concern the limit experiment only.
"""
from mpmath import mp


def scores(p, q):
    """Hold the left endpoint fixed, using q = 1-p to keep the right tail."""
    d = 1 + q**-2
    velocities = (p * (1 - mp.log(p)), (mp.log(q) + p) / q, p + p / q)
    derivatives = (-mp.log(p), mp.log(q) / q**2, d)
    return tuple((2 * v / (q**3 * d) - dv) / d
                 for v, dv in zip(velocities, derivatives))


def quantile(p, i, z):
    c, v, s = (z if j == i else 0 for j in range(3))
    a, b = 1 / (1 + c), -1 + v
    return (1 + s) * (p**a / a + (1 - (1 - p)**b) / b)


def check_score(i, p):
    def flux(x):
        velocity = mp.diff(lambda z: quantile(x, i, z), 0)
        return velocity / mp.diff(lambda u: quantile(u, i, mp.mpf(0)), x)
    assert mp.almosteq(-mp.diff(flux, p), scores(p, 1 - p)[i])


def expectation(fn):
    def integrand(p):
        return fn(scores(p, 1 - p)) + fn(scores(1 - p, p))
    return mp.quad(integrand, [0, mp.mpf("0.5")])


def quadrant(rho):
    """Independent check by conditioning the second normal on the first."""
    k = rho / mp.sqrt(1 - rho**2)
    return mp.quad(lambda x: mp.npdf(x) * mp.ncdf(k * x), [0, mp.inf])


def check_weights(label, a, b, d):
    assert a > 0 and a * d > b**2
    rho = b / mp.sqrt(a * d)
    both = mp.mpf("0.25") + mp.asin(rho) / (2 * mp.pi)
    neither = mp.mpf("0.5") - both
    assert mp.almosteq(quadrant(rho), both)
    assert mp.almosteq(quadrant(-rho), neither)
    print(label, *(mp.nstr(x, 10) for x in (rho, both, neither, both + mp.mpf("0.25"))))


def main():
    mp.dps = 40
    for i in range(3):
        for p in ("0.001", "0.2", "0.5", "0.9", "0.999"):
            check_score(i, mp.mpf(p))
        assert abs(expectation(lambda s: s[i])) < mp.mpf("1e-35")
    a, b, d, e, f, g = [expectation(lambda s: s[i] * s[j])
                        for i, j in ((0, 0), (0, 1), (1, 1), (0, 2), (1, 2), (2, 2))]
    print("free physical coordinates, rho, both, neither, marginal")
    check_weights("location", a, b, d)
    check_weights("scale", a - 2 * e + g, b - f, d)
    check_weights("both", a - e**2 / g, b - e * f / g, d - f**2 / g)

    # Gil-Pelaez at zero, using u = -Re(log phi) in the inversion integral.
    for r in map(mp.mpf, ("0.55", "0.6", "0.75", "0.9")):
        alpha = 1 / r
        phi = alpha * mp.gamma(-alpha) * (-mp.j)**alpha
        assert phi.real < 0 and phi.imag < 0
        k = phi.imag / -phi.real
        integral = mp.quad(lambda u: mp.exp(-u) * mp.sin(k * u) / u,
                           [0, 1, 4, 16, 64, 128])
        p = mp.mpf("0.5") - integral / (mp.pi * alpha)
        assert abs(p - r) < mp.mpf("1e-30")
    print("Fractional sign probabilities checked at four shapes.")


if __name__ == "__main__":
    main()
