"""Interval certificate for gamma curvature. Python 3 and python-flint 0.9.0."""
from functools import lru_cache
from math import factorial
from flint import arb as F, arb_series, ctx

ctx.prec = 200
ctx.threads = 1
ONE = F(1)


@lru_cache(None)
def psi_vals(a0):
    v = arb_series([1+F(a0),1],3).lgamma()
    return v[1], 2*v[2]


def factor(a0, y, x):
    """W and its partial derivative in a, including the a=0 extension."""
    a = F(a0)
    psi, tri = psi_vals(a0)
    # Lower CDF series from the proof, or the upper tail expansion.
    if x < 4.25:
        h, j = psi-x, tri
        u, du = ONE, F(0)
        w, dw = h, j
        i = 0
        while True:
            i += 1
            q = 1/(a+i)
            u, du = u*y*q, (du-u*q)*y*q
            h += q
            j -= q*q
            w += h*u
            dw += j*u+h*du
            if i >= 20 and i >= 2*y and u < F('1e-32'):
                # Sum the tail using geometric decay and polynomial factors.
                err = F(0, u*(i+10)**2*20)
                return w+err, dw+err
    # p, d, e are the scaled falling factorial and its two derivatives.
    z = 1/y
    p, d, e = ONE, F(0), F(0)
    g, dg = 1+a*(x-psi), x-psi-a*tri
    w = dw = F(0)
    for i in range(1,41):
        w += p*g+a*d
        dw += d*g+p*dg+d+a*e
        p, d, e = (a-i)*p*z, ((a-i)*d+p)*z, ((a-i)*e+2*d)*z
    err = F(0, 10**6*factorial(40)*z**41)
    return w*z+err, dw*z+err


@lru_cache(None)
def point(a0,x0):
    a, x = F(a0), F(x0)
    y = x.exp()
    w,dw = factor(a0,y,x)
    psi,tri = psi_vals(a0)
    k = 1+a*(x-psi)+(a-y)*w
    dk = x-psi-a*tri+w+(a-y)*dw
    mnum = k-a*dk
    th = a-y+(y*w-a)/k
    dth = y*(w-k)/k-y+(th-a+y)*th
    sec = (th+th*th-dth)/2
    if not (w > 0 and k > 0 and mnum > 0 and th > 0 and sec > 0):
        raise ArithmeticError("inconclusive corner", a0, x0)
    return w,k,mnum,th,sec


def fails(a0,a1,x0,x1):
    # Monotone corners for W,K, theta and E alpha^2.
    wl,kl,_,tu,qu = point(a0,x1)
    wu,ku,_,tl,ql = point(a1,x0)
    # Use the upper y for a lower bound on m (and conversely).
    ml = point(a0,x1)[2]/point(a1,x1)[1]
    mu = ONE.min(point(a1,x0)[2]/point(a0,x0)[1])
    if not (1-tl<ONE/3 or wu*(tu+tu*tu-2*ql)<kl/3):
        return 1
    # Lower bound on scaled lambda, then upper bounds on R and a*N^2.
    lam = (ml-ku).max(0)+wl*tl
    r = tu/(1+F(a0))
    an2 = (a1*r*r).min(a1*mu**4).min(r*mu*(1-tl)).min(mu**3*(1-tl))
    if not 3*ku*r+F(21)/10*an2 < lam:
        return 2
    # Numerators of P, C and B, still to be divided by scaled lambda.
    p = 2*ku*r
    c = (a1*r*r).min(mu*mu)
    b = mu*(1-ml)
    if not p+b < lam*(1-mu/3):
        return 3
    for coef,limit in [(132,62),(216,85),(410,94)]:
        if not p+b.min(c*coef/100)<lam*limit/100:
            return coef
    return 0


def split(a0,a1,x0,x1,depth=0):
    reason=fails(a0,a1,x0,x1)
    if not reason:
        return 1
    if depth >= 30:
        raise RuntimeError(reason,a0,a1,x0,x1)
    # Only the choice of axis is heuristic. All dyadic midpoints down
    # to this depth fit exactly in binary64. Both children are closed.
    if a1-a0 > (1+a0)*(x1-x0):
        m=(a0+a1)/2
        return split(a0,m,x0,x1,depth+1)+split(m,a1,x0,x1,depth+1)
    m=(x0+x1)/2
    return split(a0,a1,x0,m,depth+1)+split(a0,a1,m,x1,depth+1)


if __name__ == "__main__":
    if not point(5.25, 24)[3] > F("0.9"):
        raise ArithmeticError("large boundary estimate failed")
    total = 0
    for i in range(-6, 24):
        count = split(0, 5.25, i, i+1)
        total += count
        print(i, count, flush=True)
    print(f"{total} certified rectangles, {point.cache_info().currsize} corners")
