"""Numerical checks for 2026-12-29-vg-location.md. Run with Python, SciPy and mpmath."""

from math import cos, exp, expm1, gamma, log, pi, sin, sqrt

from scipy.integrate import quad
from scipy.special import kve


def constant(p):
    """Bessel density multiplier at alpha=1, beta=0."""
    return 2**(1-p)/(gamma(p)*sqrt(2*pi))


def log_density(x, p):
    v = p-.5
    return log(constant(p)) + v*log(x) + log(kve(v, x)) - x


def hellinger2(h, p):
    # Symmetry folds the integral at h/2 and cancels the factor 1/2.
    # A fourth power resolves the integrable pole. Use log x for the tail.
    def difference2(x, y):
        a, b = log_density(x, p), log_density(y, p)
        return exp(a)*expm1((b-a)/2)**2

    def near(u):
        x = h*u**4
        return 4*h*u**3*(difference2(x, x+h) + difference2(x/2, h-x/2)/2)

    def far(v):
        x = h*exp(v)
        return x*difference2(x, x+h)

    def integral(fun, end):
        return quad(fun, 0, end, epsabs=1e-24, epsrel=2e-6, limit=150)[0]

    return integral(near, 1) + integral(far, log(50/h))


def power_integral(a):
    return 4*gamma(1+a)**2*sin(pi*a/2)**2/(gamma(2+2*a)*cos(pi*a))


def leading(h, p):
    v = p-.5
    c = constant(p)
    if p == .5:
        return c*pi**2*h/(8*log(1/h))
    if p == 1:
        return h*h/8
    b = c*2**(-1-v)*gamma(-v)
    if p < .5:
        return b*power_integral(v)*h**(2*p)/2
    f0 = c*2**(v-1)*gamma(v)
    if p == .75:
        return b*b*h*h*log(1/h)/(16*f0)
    return b*b*power_integral(2*v)*h**(4*p-1)/(8*f0)


def window_ratios(center, v):
    # Choose the index using log n, not log(1/h), in both windows.
    b = -expm1(-v)/v
    correction = exp(-2*v)/b if center == .5 else b
    ratios = []
    for n in (1e5, 1e8, 1e11):
        p = center + v/(2*log(n))
        h = log(n)/n if center == .5 else 1/sqrt(n*log(n))
        ratios.append(hellinger2(h, p)/hellinger2(h, center)/correction)
    return ratios


def escape_ratio(p, s, hits):
    # Compare the tilted Bessel likelihood to the gamma path with r=1.
    # Use the exact center and absorb exp(beta*x) into the scaled K.
    alpha = (1+s)/2
    v = p-.5
    ratio = (s/(s+1))**(hits*(2*p-1))
    for x in (.25, 1., 3.):
        bessel = constant(p)*s**p*(x/alpha)**v*kve(v, alpha*x)
        ratio *= bessel*gamma(p)/x**(p-1)
    return ratio


def main():
    import mpmath as mp

    with mp.workdps(40):
        # Shape two, r=1, b=mu-1/alpha=0. Compare observation scores
        # on both sides of the two knots using the Bessel formula.
        def log_vg(x, alpha):
            a = mp.mpf(alpha)
            y = x-1/a
            z = a*abs(y)
            return (2*mp.log((2*a-1)/2)+(a-1)*y+mp.log(2/mp.sqrt(2*mp.pi))
                    + mp.mpf('1.5')*mp.log(abs(y)/a)+mp.log(mp.besselk(1.5, z)))

        for x in (mp.mpf('.25'), mp.mpf('.75'), mp.mpf('1.5'), mp.mpf(4)):
            scores = [mp.diff(lambda u: log_vg(u, a), x) for a in (1, 2)]
            if x < 1:
                assert scores[0] < scores[1]
            else:
                for a, score in zip((1, 2), scores):
                    assert abs(score-(-1+1/x)) < mp.mpf('1e-35')
                    expected = (2-mp.mpf(1)/a)**2/4*mp.exp(mp.mpf(1)/a-x)*x
                    assert abs(mp.exp(log_vg(x, a))-expected) < mp.mpf('1e-35')
                assert log_vg(x, 1) < log_vg(x, 2)
        print("Shape-two right scores agree while likelihoods differ")

        for tilt in (0, .5, 10):
            def score(alpha):
                q = 4*alpha*mp.besselk(.75, 4*alpha)/mp.besselk(.25, 4*alpha)
                return 1 + 1.5*tilt**2/(alpha**2-tilt**2) - q/2

            root = mp.findroot(score, (tilt+.2, tilt+.4))
            assert root > tilt and abs(score(root)) < mp.mpf("1e-35")
            print(f"Profile alpha for beta={tilt} and gap 4 = {mp.nstr(root, 25)}")

    print("H^2 / leading term")
    shifts = (1e-3, 1e-5, 1e-7)
    print("index  ", *(f"{h:10g}" for h in shifts))
    for p, tolerance in ((.25, .01), (.5, .16), (.625, .03), (.75, .25), (1., 1e-5)):
        ratios = [hellinger2(h, p)/leading(h, p) for h in shifts]
        print(f"{p:5g}  ", *(f"{r:10.6f}" for r in ratios))
        assert abs(ratios[-1]-1) < min(abs(ratios[0]-1), tolerance)

        if p == .75:
            # Remove the bounded term in H^2/h^2 by differencing in log h.
            a, b = (log(1/h) for h in shifts[-2:])
            slope = (ratios[-1]*b-ratios[-2]*a)/(b-a)
            print(f"Critical log slope / prediction = {slope:.6f}")
            assert abs(slope-1) < .01

    print("Window / transition distance squared, divided by limiting ratio")
    for center in (.5, .75):
        for v in (-1, 1):
            ratios = window_ratios(center, v)
            print(f"{center:g} {v:+d} ", *(f"{r:10.6f}" for r in ratios))
            # Logarithmic convergence is slow, particularly near the pole.
            assert abs(ratios[-1]-1) < (.2 if center == .5 else .05)

    print("Likelihood / gamma-path equivalent at p=3/4 with two hits")
    for s in (1e2, 1e4, 1e6):
        ratio = escape_ratio(.75, s, 2)
        print(f"{s:g}  {ratio:.8f}")
        assert abs(ratio-1) < 5/s


if __name__ == "__main__":
    main()
