"""Independent GH calculations for #155. Run with Python and mpmath."""

import mpmath as mp


def partition(k, a, b):
    if not b:
        return mp.gamma(-k)*(a/2)**k
    return 2*(a/b)**(k/2)*mp.besselk(k, mp.sqrt(a*b))


def density(y, index, alpha, beta, delta):
    # Use only analytic Bessel functions, including on the skew t face.
    y, k, a, b, d = map(mp.mpf, (y, index, alpha, beta, delta))
    return (mp.exp(b*y)*partition(k-mp.mpf(".5"), d*d+y*y, a*a)
            / (mp.sqrt(2*mp.pi)*partition(k, d*d, a*a-b*b)))


def check(label, actual, target, tolerance="1e-12"):
    relative = abs(actual/target-1)
    print(f"{label:<39} {mp.nstr(actual, 16):>21}   relative error {mp.nstr(relative, 4)}")
    assert relative < mp.mpf(tolerance), (label, actual, target)


def spikes_and_ties():
    def at_extreme(k, t):
        return mp.fsum(mp.log(density(y, k, t, t-1, 1/t)) for y in (0, 0, 1, 2, 3))

    t = mp.mpf("1e32")
    for k, power in ((".75", ".5"), ("-.6", ".2"), ("-1", "-1")):
        slope = (at_extreme(k, 2*t)-at_extreme(k, t))/mp.log(2)
        check("Extreme spike exponent, index "+k, slope, mp.mpf(power))
    check("Off-center concentration", density(1, 2, t*mp.sqrt(2), t, 1),
          mp.sqrt(t/(4*mp.pi)))
    # Two hits, one miss, p=1. Send delta to zero at bounded rates.
    d = 1/t
    product = density(0, -1, 2, 1, d)**2*density(1, -1, 2, 1, d)
    trace = mp.exp(1)*partition(mp.mpf("-1.5"), mp.mpf(1), 4)/(8*mp.sqrt(2*mp.pi))
    check("Fixed-rate critical product", product, trace)
    # One hit, one miss, p=1 and L=1. Integrate over inverse gamma
    # directly instead of using the scaled Bessel formula.
    for shift in (0, 1):
        g = mp.quad(lambda v: mp.exp(-(1+(shift-v)**2)/(2*v)) /
                    (2*mp.sqrt(2*mp.pi*v)*v**2), [0, 1, mp.inf])
        product = mp.fprod(density(x+shift*d, -1, t, t-d, d) for x in (0, 1))
        check(f"Drifting critical product, d={shift}", product, g/2)
    ratio = density(0, ".75", 1, 0, 1)*density(2000, ".75", 1, 0, 1)
    ratio /= density(1000, ".75", 1, 0, 1)**2
    assert ratio > 1
    print("Separated pair, likelihood ratio at the endpoint vs midpoint", mp.nstr(ratio, 9))


def normal_limits():
    t = mp.mpf("1e14")
    for y in (-2, 0, 1):
        ref = mp.exp(-mp.mpf(y*y)/2)/mp.sqrt(2*mp.pi)
        check(f"Normal, fixed mixing mode, x={y}", density(y, 0, t, 0, t), ref)
        # lambda=0, delta=1, w=1/t, h=t, b=sqrt(t), mu=-b.
        b = mp.sqrt(t)
        check(f"Normal, moving location, x={y}",
              density(y+b, 0, t*mp.sqrt(1+t), t*b, 1), ref, "1e-6")


def tilt_precision():
    # Use the binary64 input index, keeping the gap separate from the tilt.
    def mean(p, gap):
        gamma = mp.sqrt(gap*(4-gap))
        return (2-gap)*mp.besselk(p-1, gamma)/(gamma*mp.besselk(p, gamma))

    p = mp.mpf(1.01)
    t = mp.findroot(lambda z: mean(p, mp.power(10, z))-90, (-102, -100))
    check("Unresolvable interior tilt gap", mp.power(10, t), mp.mpf("3.15211489224134e-101"))
    ulp = mp.power(2, -52)
    check("Mean at last interior tilt", mean(p, ulp), mp.mpf("29.453027340744662"))
    p = mp.mpf("1.5")
    target = mp.mpf(1.9999998)
    assert mean(p, 12*ulp) < target < mean(p, 11*ulp)
    assert abs(mean(p, 11*ulp)-target) < abs(mean(p, 12*ulp)-target)


@mp.workdps(150)
def deep_log_values():
    # Compare uncentered log kernel heights. All integral corrections
    # together are below 2000 here by the bounds in the note.
    a = mp.mpf(1.189927540977816e82)
    b = mp.mpf(-1.1899275409778158e82)
    g2 = a*a-b*b
    assert a*mp.sqrt(g2) > mp.mpf("1e155")

    def peak(k, inverse, direct):
        t = mp.log(mp.sqrt(inverse/direct))+mp.asinh(k/mp.sqrt(inverse*direct))
        assert 0 < t < 30
        assert (inverse*mp.exp(-t)+direct*mp.exp(t)) < mp.mpf("1e199")
        return t, k*t-(inverse*mp.exp(-t)+direct*mp.exp(t))/2

    for order in (-a, a):
        _, prior = peak(order, a*a, g2)
        for x, side, ref in [(-7.070762681038584e89, -1, "-1.93571491690082875e134"),
                             (-7.070762680948423e89, 1, "-2.90405341369196146e127"),
                             (-7.070762680948357e89, 1, "-2.40666227808207070e128")]:
            y = mp.mpf(x)+a
            _, density = peak(order-mp.mpf(".5"), a*a+y*y, a*a)
            t, tail = peak(order, a*a+y*y, a*a)
            z = side*(y*mp.exp(-t/2)-b*mp.exp(t/2))
            assert 2 < z < mp.mpf("1e119")
            check("Deep GH log density", density+b*y-prior, mp.mpf(ref))
            check("Deep GH log tail", tail+b*y-prior, mp.mpf(ref))


def broad_quantiles():
    z = mp.mpf(3.5889952566836855e-73)
    mass = 2*mp.besselk(0, mp.sqrt(3)*z*z)
    for prob, ref in [(.546096186597905, "-2.26875961590729614e-60"),
                      (.49148656793811457, "9.00727407954652413e-71")]:
        p = mp.mpf(prob)
        s = 1 if p < .5 else -1
        tail = min(p, 1-p)
        a, b = (2-s)*z*z/2, (2+s)*z*z/2
        u = -mp.euler-tail*mass-mp.log(a)
        assert u > 0 and a*mp.exp(u) < mp.mpf("1e-130")
        step, margin = mp.mpf("1e-55"), mp.mpf("1e-68")
        assert mp.exp(-b)*mp.e1(a*mp.exp(u-step))/mass > tail+margin
        assert mp.e1(a*mp.exp(u+step))/mass < tail-margin
        check(f"Broad GH upper quantile {prob}", z*(s*mp.sinh(u)-1), mp.mpf(ref))


def skew_t():
    check("Skew t endpoint likelihood",
          mp.fsum(mp.log(density(y, -2, 2, 2, 1)) for y in range(3)),
          mp.mpf("-4.086280720285978"))
    # alpha=2, delta=1. The tail constant is 1/Gamma(p).
    for p in map(mp.mpf, (".5", "1", "1.5", "2", "3")):
        def m(t):
            return partition(-p, mp.mpf(1), t*(4-t))/(2**p*mp.gamma(p))
        t = mp.mpf("1e-23")
        h2 = 1-m(t/2)/mp.sqrt(m(t))
        if p < 2:
            integral = mp.log(2) if p == 1 else mp.gamma(-p)*(1-2**(1-p))
            ref = t**p*integral/(2*mp.gamma(p))
        elif p == 2:
            ref = t**2*mp.log(1/t)/8
        else:
            variance = 1/(2*(p-1))+1/((p-1)**2*(p-2))
            ref = t**2*variance/8
        check(f"Skew t squared distance, p={p}", h2, ref, ".05" if p == 2 else "2e-9")


if __name__ == "__main__":
    with mp.workdps(85):
        spikes_and_ties()
        normal_limits()
        tilt_precision()
        deep_log_values()
        broad_quantiles()
        skew_t()
