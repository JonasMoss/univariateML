"""Held-inflation examples. Python 3 and mpmath, with assertions enabled.

The negative binomial cover and height comparisons use interval arithmetic.
Binomial sample switches below are numerical cross-checks of the written proof.
"""
from functools import lru_cache
from math import expm1
from mpmath import iv, mp

iv.dps = 40
mp.dps = 55
indices = tuple(range(6)) + tuple(range(14))


@lru_cache(None)
def bracket(t):
    # Floating point proposes the interval only. The sign check proves it.
    A = sum(1/(1+j*t) for j in indices)/20
    a, b = 0., 5.
    for _ in range(54):
        v = (a+b)/2
        if v/expm1(v) > A:
            a = v
        else:
            b = v
    v = iv.mpf([a-1e-12, b+1e-12])
    d = iv.mpf(t)
    target = sum(1/(1+j*d) for j in indices)/20
    assert v.a/(iv.exp(v.a)-1) > target > v.b/(iv.exp(v.b)-1)
    return v


def chart(l, r):
    d = iv.mpf([l, r])
    v = iv.mpf([bracket(l).a, bracket(r).b])
    u = v/d
    f = [1/(1+j*d) for j in indices]
    A = sum(f)/20
    Ap = -sum(j*x**2 for j, x in zip(indices, f))/20
    App = sum(j*j*x**3 for j, x in zip(indices, f))/10
    # H(v) = v/(exp(v)-1) = A
    Hp = A*(1-A-v)/v
    assert Hp < 0
    Hpp = (Hp*(-2*A-v)-A)/v
    vp = Ap/Hp
    vpp = (App-Hpp*vp**2)/Hp
    up = (vp-u)/d
    upp = (vpp-2*up)/d
    V = 20*A/u
    Vp = (20*Ap-V*up)/u
    Vpp = (20*App-2*Vp*up-V*upp)/u
    G = -up*(3-V)*(V-2)-Vp
    Gp = -upp*(3-V)*(V-2)-up*(5-2*V)*Vp-Vpp
    return V, Vp, G, Gp


def cover(l, r, index, sign):
    result = chart(l, r)
    if result[1] > 0 and sign*result[index] > 0:
        return 1
    mid = (l+r)/2
    assert l < mid < r
    return cover(l, mid, index, sign) + cover(mid, r, index, sign)


def height(l, r, rho):
    d = iv.mpf([l, r])
    v = iv.mpf([bracket(l).a, bracket(r).b])
    u = v/d
    return (sum(iv.log(1+j*d) for j in indices)
            + 20*iv.log((1-iv.exp(-v))/d) - 2*u
            + iv.log(rho/(1-rho)+iv.exp(-u)))


def residual(t, rho):
    u = bracket(t)/iv.mpf(t)
    V = chart(t, t)[0]
    assert 2 < V < 3
    return (1-rho)*iv.exp(-u)*(3-V) - rho*(V-2)


def peak(l, r, rho):
    assert residual(l, rho) > 0 > residual(r, rho)
    for _ in range(27):
        mid = (l+r)/2
        val = residual(mid, rho)
        if val > 0:
            l = mid
        elif val < 0:
            r = mid
        else:
            raise ArithmeticError("inconclusive root bracket")
    return height(l, r, rho)


def negative_binomial():
    assert chart(.06, .06)[0] < 2 and chart(1.75, 1.75)[0] > 3
    cuts = [.06, .105, .125, .68, .73, 1.75]
    counts = [cover(l, r, i, s) for l, r, (i, s) in zip(cuts, cuts[1:],
              [(2, -1), (3, 1), (2, 1), (3, -1), (2, -1)])]
    print("Certified negative binomial intervals", counts)
    for rho, sign in [(".04748", -1), (".04749", 1)]:
        h = iv.mpf(rho)
        diff = peak(.073, .076, h)-peak(1.12, 1.15, h)
        assert sign*diff > 0
        print("Inflation", rho, "large minus small size log height", diff)


def binomial():
    # Independent numerical check in the public p coordinate.
    def value(N, c):
        def score(p):
            q = 1-p
            return 8/p-(7*N-8)/q-26*N*q**(N-1)/(c+q**N)
        p = mp.findroot(score, (mp.mpf(".249")/N, mp.mpf(".251")/N))
        q = 1-p
        return 26*mp.log(c+q**N) + 6*mp.log(N*p*q**(N-1)) + mp.log(
            N*(N-1)//2*p**2*q**(N-2))

    limit = mp.exp(-mp.mpf(1)/4)/25
    last = mp.mpf(1)/25
    for N in (100, 1000, 10000):
        c = mp.findroot(lambda c: value(N+1, c)-value(N, c),
                        (limit, limit+mp.mpf('.90')/N))
        assert limit < c < last
        assert abs(value(N+1, c)-value(N, c)) < mp.mpf('1e-40')
        assert max(value(N-1, c), value(N+2, c)) < value(N, c)
        print("Binomial", N, N+1, "inflation", mp.nstr(c/(1+c), 16))
        last = c


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Enable assertions")
    negative_binomial()
    binomial()
