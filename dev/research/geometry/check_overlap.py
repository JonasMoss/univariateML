"""Rational certificates for the iid total variation bound at n H² approaching one.

Run with ordinary Python 3. Polynomials use ascending power coefficients.
All finite checks use fractions. Analytic tail justifications are in comments.
"""

from fractions import Fraction as Q
from math import comb, factorial


def multiply(*factors):
    out = [Q(1)]
    for factor in factors:
        product = [Q(0)] * (len(out) + len(factor) - 1)
        for i, a in enumerate(out):
            for j, b in enumerate(factor):
                product[i+j] += a*b
        out = product
    return out


def combine(*terms):
    out = [Q(0)] * max(len(poly) for _, poly in terms)
    for scale, poly in terms:
        for i, coeff in enumerate(poly):
            out[i] += scale*coeff
    return out


def bernstein(poly, left, right):
    """Coefficients on [left, right], giving a convex hull bound."""
    n = len(poly) - 1
    # Expand poly(left + (right-left)*t) in the power basis.
    power = [(right-left)**i * sum(poly[j]*comb(j, i)*left**(j-i)
                                   for j in range(i, n+1))
             for i in range(n+1)]
    return [sum(power[i]*Q(comb(k, i), comb(n, i)) for i in range(k+1))
            for k in range(n+1)]


def check_characteristic():
    # A=(1-cos x)/(cosh x-1), B=(sinh x-sin x)/(cosh x-1).
    # For |x|>=4, the positive Taylor series gives cosh x-1 > 25.
    # A <= 2/25 and |B| <= 1+2/25 by sinh |x| <= cosh x.
    assert sum(Q(4**i, factorial(i)) for i in range(2, 11, 2)) > 25
    assert (1-Q(2, 25)) * (1-Q(27, 25)**2/2) > Q(31, 100)
    # For |x|<=4 let t=x². Upper bound 1-cos x by t*N and
    # lower bound cosh x-1 by t*D, so A<=N/D<=1.
    D = [Q(1, factorial(2*i+2)) for i in range(5)]
    N = [(-1)**i*a for i, a in enumerate(D)]
    # B² <= U/D². For (sinh x-sin x)/x³ the positive Taylor
    # series has ratio <= r from the x⁸ term onward.
    r = Q(4**4, 12*13*14*15)
    assert Q(2, factorial(11))/(1-r) < Q(1, 19000000)
    F = [Q(1, 3), 0, Q(1, 2520), 0, Q(1, 19000000)]
    U = [0] + multiply(F, F)
    # h(y)=1-y/2+y²/24-y³/720 is decreasing on y>=0
    # (derivative has negative discriminant) and h(B²)<=cos B.
    # e^A <= 1+A+.72 A² since 0<=A<=1 and e<2.72.
    assert sum(Q(1, factorial(i)) for i in range(7)) + Q(1, factorial(7))*Q(8, 7) < Q(272, 100)
    y = Q(9, 4)
    assert 1-y/2+y*y/24-y**3/720 < Q(31, 100)  # Hence |B|<1.5.
    c = Q(31, 100)
    # D⁶ [h(U/D²) - .31(1+N/D+.72(N/D)²)]
    poly = combine((1-c, multiply(*([D]*6))),
                   (-Q(1, 2), multiply(U, D, D, D, D)),
                   (Q(1, 24), multiply(U, U, D, D)),
                   (-Q(1, 720), multiply(U, U, U)),
                   (-c, multiply(N, D, D, D, D, D)),
                   (-c*Q(72, 100), multiply(N, N, D, D, D, D)))
    assert len(poly) == 28
    least = min(bernstein(poly, Q(0), Q(16)))
    assert least > Q(17, 10000)
    print("Characteristic polynomial minimum coefficient", least)


def check_overlap():
    # For s>=6, .015s² > .23+.25. For 0<=s<=6 lower bound
    # e^(-s) by Taylor through 21 and upper bound cos s through 20.
    poly = [Q((-1)**i, factorial(i)) for i in range(22)]
    poly[0] -= Q(23, 100)
    poly[2] += Q(15, 1000)
    for i in range(11):
        poly[2*i] -= Q((-1)**i, 4*factorial(2*i))
    least = min(min(bernstein(poly, Q(6*j, 16), Q(6*(j+1), 16)))
                for j in range(16))
    assert least > Q(6, 10000)
    print("Overlap polynomial minimum coefficient", least)


if __name__ == "__main__":
    check_characteristic()
    check_overlap()
    overlap = (Q(23, 100)-2*Q(15, 1000)+Q(31, 400))/Q(272, 100)
    assert overlap > Q(1, 10)
    print("Asymptotic overlap lower bound exceeds", overlap)
