"""Exact rational checks for the two deterministic Gaussian bounds in #87."""
from fractions import Fraction as Q
from math import factorial


def series(x, n, integrated=False):
    # Taylor polynomial of exp(-x), or its integral from 0 to x with
    # argument u^2/2. For nonnegative arguments even orders bound above.
    if integrated:
        return sum(x*(-x*x/2)**j/((2*j+1)*factorial(j)) for j in range(n+1))
    return sum((-x)**j/factorial(j) for j in range(n+1))


def atan(x, n):
    return sum((-1)**j*x**(2*j+1)/(2*j+1) for j in range(n+1))


# Machin's identity, alternating enclosures and the standard normal density at 0.
PI_LO = 16*atan(Q(1, 5), 15) - 4*atan(Q(1, 239), 4)
PI_HI = 16*atan(Q(1, 5), 16) - 4*atan(Q(1, 239), 5)
C_LO, C_HI = Q(".3989422804"), Q(".3989422805")
assert 2*PI_HI*C_LO**2 < 1 < 2*PI_LO*C_HI**2


def survival(x):
    """Bounds on P(N(0,1) >= x) rounded out to a decimal grid."""
    if x < 0:
        lo, hi = survival(-x)
        return 1-hi, 1-lo
    lo = Q(1, 2) - C_HI*series(x, 50, True)
    hi = Q(1, 2) - C_LO*series(x, 51, True)
    den = 10**10
    return Q((lo*den)//1, den), -Q((-hi*den)//1, den)


def loss(x):
    lo, hi = survival(x)
    assert 0 < lo < hi < 1
    # -log(1-q), with the remaining denominators replaced by 65.
    def partial(q):
        return sum(q**k/k for k in range(1, 65))
    return partial(lo), partial(hi)+hi**65/(65*(1-hi))


def lower():
    s, k = Q(".885"), Q(5, 3)
    lo, hi = loss(-s)
    assert k < lo < hi < Q("1.671")
    dx = Q(5, 32)
    area = dx*sum(loss(-s+dx*(j+Q(1, 2)))[0] for j in range(32))
    assert area > Q("1.4805") > s*hi
    # At this proposed survival probability the branching map is above it.
    p = Q(".67575")
    assert series(k*p, 20) < 1-p
    print("Gaussian hard probability > .67575")


def upper():
    a, d, z = Q("2.4"), Q("2.1"), Q(".7")
    h, mean, p, t = Q(".44339"), Q(".6697"), Q("1.86"), Q(".781")
    q_lo, q_hi = survival(z)
    f_lo = C_LO*series(z*z/2, 15)
    f_hi = C_HI*series(z*z/2, 16)
    assert d-loss(-d/a)[1] > h
    assert a*q_hi/f_lo < p
    assert loss(z)[1]*(1+a*(f_hi/q_lo-z)) < mean
    # Check the fractional power by raising to denominator 50.
    c_lo, c_hi = Q(".3488"), Q(".349")
    assert c_lo**50 < (h/t)**93 < c_hi**50
    assert (1+p)*c_hi < 1
    assert series(d+a*z, 31) > Q(".02282")
    assert Q(".02282")*c_lo*(1+p-p*mean/t) > Q(".01006")
    print("Gaussian hard probability < .98994")


if __name__ == "__main__":
    lower()
    upper()
