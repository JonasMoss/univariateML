"""Independent local checks for the held hyperbolic tests in #143.

Use the original scores from check.py without a chart or profiled shapes.
These checks do not establish global optimality.
"""
import mpmath as mp
from check import check, scores


def held_delta():
    x = (-3, -1, 0, mp.mpf(".25"), 1, 2, 6)

    def score(a, b, m):
        da, db, _, dm = scores(x, a, b, 1, m)
        return da, db, dm

    p = mp.findroot(score, (.65, .15, -.18))
    for got, want in zip(p, (".6393902381733", ".1511039567916", "-.1798762793737")):
        check(got, mp.mpf(want), "1e-13")
    for residual in score(*p):
        check(residual, 0)
    print("Fixed delta", mp.nstr(tuple(p), 20))


def equal_radii():
    def score(d):
        return scores((-1, 1), 2, mp.mpf(".5"), d, 0)[2]

    d = mp.findroot(score, (1, 2))
    check(score(d), 0)
    check(d, mp.mpf("1.521814564676"), "1e-12")
    print("Equal radii", mp.nstr(d, 20))


def fixed_threshold():
    y = [t + mp.mpf(".1") for t in (0, 0, 0, 1, 3)]

    def ll(v, z):
        return len(y)*mp.log(v/(2*z*mp.besselk(1, z))) - sum(
            v*t + z*z/(v*t) for t in y)/2

    def score(v, z):
        return mp.diff(ll, (v, z), (1, 0)), mp.diff(ll, (v, z), (0, 1))

    v, z = mp.findroot(score, (2.2, .07))
    for residual in score(v, z):
        check(residual, 0)
    check(v, mp.mpf("2.237771297456"), "1e-12")
    check(z, mp.mpf(".07080579029412"), "1e-13")
    check(ll(v, z), mp.mpf("-4.467197973592"), "1e-12")
    print("Fixed GIG threshold", mp.nstr((v, z, ll(v, z)), 20))


if __name__ == "__main__":
    held_delta()
    equal_radii()
    fixed_threshold()
