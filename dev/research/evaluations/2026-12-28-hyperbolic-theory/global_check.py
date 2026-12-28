"""Independent stationary points for the all-free hyperbolic tests (#143).

Use the public likelihood and the one-sided density directly. This checks
local numerical values. Global isolation is a separate C++ calculation.
"""
import mpmath as mp

mp.mp.dps = 60
K = mp.besselk


def interior(last, start):
    sample = [
        (mp.mpf(x), n) for x, n in [
            ("-17.2", 1), ("-1.2", 51), ("-.72", 24), ("-.24", 24),
            (".24", 24), (".72", 24), ("1.2", 51), (last, 1)
        ]
    ]

    def score(a, b, d, m):
        gamma = mp.sqrt(a*a-b*b)
        z = d*gamma
        r = K(0, z)/K(1, z)
        D = (2+z*r)/gamma**2
        terms = [(x-m, mp.hypot(x-m, d), n) for x, n in sample]
        return (
            a*D-1/a-sum(n*R for y, R, n in terms)/200,
            sum(n*y for y, R, n in terms)/200-b*D,
            gamma*r-a*d*sum(n/R for y, R, n in terms)/200,
            a*sum(n*y/R for y, R, n in terms)/200-b,
        )

    a, b, d, m = mp.findroot(score, start)
    assert a > abs(b) and d > 0
    assert max(map(abs, score(a, b, d, m))) < mp.mpf("1e-48")
    gamma = mp.sqrt(a*a-b*b)
    ll = 200*mp.log(gamma/(2*a*d*K(1, d*gamma)))
    ll += sum(n*(b*(x-m)-a*mp.hypot(d, x-m)) for x, n in sample)
    print("Interior", mp.nstr((a, b, d, m, ll), 20))
    return ll


def side():
    x = [mp.mpf(i)/1000 for i in (655, 760, 829, 889, 944, 1000, 1059,
                                   1125, 1206, 1315, 1526)]

    def likelihood(mu, v, z):
        return len(x)*mp.log(v/(2*z*K(1, z))) - sum(
            v*(t-mu)+z*z/(v*(t-mu)) for t in x)/2

    def score(*args):
        return tuple(mp.diff(likelihood, args, orders) for orders in
                     ((1, 0, 0), (0, 1, 0), (0, 0, 1)))

    sol = mp.findroot(score, (.2, 15, 11))
    assert sol[0] < min(x) and min(sol[1], sol[2]) > 0
    val = likelihood(*sol)
    print("GIG", mp.nstr((*sol, val), 20))
    return val


if __name__ == "__main__":
    assert abs(interior("17.2", (1.25, 0, 1, 0)) + mp.mpf("334.0228578452433")) < 1e-12
    assert abs(interior("22", (1.2, .14, .8, -.2)) + mp.mpf("339.5743292701541")) < 1e-12
    assert abs(side() - mp.mpf(".3091400384604996")) < 1e-13
