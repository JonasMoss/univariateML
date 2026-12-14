"""Deterministic checks for the held-coordinate pointwise likelihoods."""
import mpmath as mp


def check_normal_nig():
    # Reconstruct physical coefficients and evaluate the Bessel density,
    # independently of the Hermite expansion in extra-nig-normal.md.
    M, s, delta, beta = map(mp.mpf, ("0.35", "1.2", "2.1", "-0.7"))

    def gain(A, B, z, fixed_scale):
        T = A*A + B
        a, b, d, mu = mp.sqrt(T)/(s*B), A/(s*B), s*mp.sqrt(B)/T, M-s*A/T
        g = mp.sqrt((a-b)*(a+b))
        assert abs(mu+b*d/g-M) < mp.mpf("1e-42")
        assert abs(d*a*a/g**3-s*s) < mp.mpf("1e-42")
        if fixed_scale:
            assert abs(d-delta) < mp.mpf("1e-42")
            assert abs(a*abs(A)**3*delta**2/s - 1) < 6*A*A
            assert abs((a-abs(b))*2*s*abs(A) - 1) < A*A
        else:
            assert abs(b-beta) < mp.mpf("1e-42")
        x = M+s*z-mu
        r = mp.sqrt(d*d+x*x)
        return (mp.log(a*d/(mp.pi*r)) + mp.log(mp.besselk(1, a*r)) +
                d*g+b*x + mp.log(s*mp.sqrt(2*mp.pi)) + z*z/2)

    for z in map(mp.mpf, ("-2.3", "0.4", "1.7")):
        h3, h4 = z**3-3*z, z**4-6*z*z+3
        for A in map(mp.mpf, ("0.01", "0.001", "0.0001")):
            k = (delta/s)**2
            T = 2*A*A/(1+mp.sqrt(1-4*k*A*A))
            B = k*T*T
            slope = (gain(A, B, z, True)-gain(-A, B, z, True))/(2*A)
            assert abs(slope-h3/2) < 50*A*A
        B = mp.mpf("1e-10")
        slope = gain(beta*s*B, B, z, False)/B
        assert abs(slope-beta*s*h3/2-h4/8) < 50*B
    print("NIG physical moments, both normal scores and fixed-scale orders passed")


def check_pareto():
    # Unit rate on log excesses, held scale one. Compare the finite
    # beta density to a sharp law with log endpoint e and the same rate.
    def gain(p, t, sample, e):
        constant = mp.loggamma(p+t)-mp.loggamma(p)-mp.loggamma(1+t)
        return len(sample)*(constant-e) - (p+t)*mp.fsum(
            mp.log1p(mp.exp(-y/t)) for y in sample)

    ys = list(map(mp.mpf, ("0.3", "0.5", "1.1", "2.1")))  # mean one
    for p in map(mp.mpf, ("0.5", "1", "1.01", "2.5")):
        gains = [gain(p, mp.mpf(t), ys, 0) for t in ("0.001", "0.1", "1", "4")]
        assert (max(gains) < 0 if p <= 1 else gains[0] > 0)

    # Deterministic scaled spacings E_i=i give an exact geometric sum.
    e, u, d = map(mp.mpf, ("0.1", "2", "0.4"))
    limit = d+mp.euler*u-mp.exp(d/u)/mp.expm1(1/u)
    errors = []
    for n in (32, 128, 512):
        ys = [e+mp.mpf(i)/n for i in range(1, n+1)]
        p = mp.expm1((n*e+d)/u)
        errors.append(abs(gain(p, u/n, ys, e)-limit))
    assert errors[2] < mp.mpf("0.007") and errors[2] < errors[1]/3 < errors[0]/9
    print("GB2 sharp comparison passed, displaced endpoint errors",
          [float(x) for x in errors])


def check_gev():
    # At the lower free-shape bound, the standardized upper gap y is
    # exponential. Differentiate the original GEV density at fixed data.
    def score(y):
        def log_density(xi):
            t = 1+xi*(1-y)
            return -(1+1/xi)*mp.log(t)-t**(-1/xi)
        return mp.diff(log_density, -1, direction=1)

    with mp.workdps(32):
        mean = mp.quad(lambda y: score(y)*mp.exp(-y), [0, 1, mp.inf])
        assert abs(mean+1) < mp.mpf("1e-25")
    print("GEV expected inward score at shape -1", float(mean))


if __name__ == "__main__":
    with mp.workdps(70):
        check_normal_nig()
        check_pareto()
        check_gev()
