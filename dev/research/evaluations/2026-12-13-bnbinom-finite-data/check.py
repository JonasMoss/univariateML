"""All-free BNB finiteness. Exact polynomial checks and Arb covers.

Run with python-flint 0.9.0. See ../2026-12-13-bnbinom-finite.md for
the inequalities, monotonicity justifications and unbounded tails.
"""
from functools import lru_cache
from math import factorial

from flint import arb, ctx, fmpq as Q, fmpq_poly as Poly

ctx.prec = 128
ctx.threads = 1
half = Q(1, 2)
bound = Q(89, 500)
cache = lru_cache(maxsize=65536)


def polynomial_checks():
    x = Poly([0, 1])
    y = x + 4
    den = y**15
    for j in range(4):
        den *= (x+j)**5

    def quotient(divisor):
        q, rem = divmod(den, divisor)
        assert not rem
        return q

    def kernel(k):
        # Numerators of bounds on |polygamma(k,x)| with common denominator den.
        value = sum(factorial(k)*quotient((x+j)**(k+1)) for j in range(4))
        bernoulli = [(0, 1), (1, half), (2, Q(1, 6)), (4, -Q(1, 30)),
                     (6, Q(1, 42)), (8, -Q(1, 30)), (10, Q(5, 66))]
        for i, c in bernoulli:
            term = c*Q(factorial(k+i-1), factorial(i))*quotient(y**(k+i))
            if i == 10:
                return value, value+term
            value += term

    def positive(poly, start=0):
        shifted = poly(x+start)
        assert shifted and all(c >= 0 for c in shifted.coeffs())
        assert start == 0 or shifted[0] > 0

    (P, Pu), (L, Lu), (R, Ru), (_, Su) = map(kernel, range(1, 5))
    positive(2*L**2 - Pu*Ru)
    positive(6*P*L*R - 6*Lu**3 - Pu**2*Su)
    positive(P**3 - 4*x**3*den*(2*Lu**2-P*R))
    positive(2*(x-half)**2*(den**2*(R*P-Lu**2)-Pu**4) + P**4, Q(9, 2))
    positive((x-Q(9, 20))*P-den, Q(9, 2))


@cache
def f(t):
    return 1/arb(2).zeta(arb(t)) if t else arb(0)


@cache
def p(t):
    return 2*arb(3).zeta(arb(t))*f(t)**2 if t else arb(0)


@cache
def second(t):
    return 2*p(t)**2/f(t)-6*arb(4).zeta(arb(t))*f(t)**2 if t else arb(2)


@cache
def psi(t):
    return arb(t).digamma()


@cache
def slope(a, r):
    return (f(a+r)-f(a))/r if r else p(a)


@cache
def mixed(a, r, b):
    if not r:
        return (p(a+b)-p(a))/b if b else second(a)
    return (slope(a+b, r)-slope(a, r))/b if b else (p(a+r)-p(a))/r


@cache
def mu(a, r):
    return (psi(a+r)-psi(a))/r if r else 1/f(a)


def N(x):
    return arb(x).log1p()/x if x else arb(1)


@cache
def ratio(a, r):
    return mu(a, r)*(a-half)/N(r/(a-half))


@cache
def W(a, r, b):
    # Normalized mixed digamma difference, including both removable edges.
    if not r:
        if not b:
            return p(a)*((a-half)/f(a))**2
        return (1/f(a)-1/f(a+b))*(a-half)*(a+b-half)/b
    if not b:
        return W(a, b, r)
    return (psi(a+r)+psi(a+b)-psi(a)-psi(a+r+b))/arb(r*b/((a-half)*(a+r+b-half))).log1p()


def chord(a, r, b, A, R, B):
    left = slope(a, r)*slope(a, b)-f(A)*mixed(a, r, b)
    right = f(A)/A/(B*mu(B, A))*(1+f(a+b+R)/f(a+b))/2
    return left > right


def chord_tail(a, A):
    # b >= 64. Split at r = 12.
    for lower, multiplier in [(p(a), 1+6/(64-half)), (slope(a, Q(12)), 1+32/(64-half))]:
        assert lower*(1-half/64)-f(A)/64 > f(A)/A*multiplier


def moment(a, r, b, A, R, B):
    left = slope(a, r)*slope(a, b)-f(A)*mixed(a, r, b)
    d = a-half
    right = (W(A, R, B)*N(r*b/((A-half)*(A+r+b-half)))
             * f(a+r+b)/(d+r+b)*f(a+b)/(d+b)*f(A+R)/(A+R)
             * ratio(A+B, R)/ratio(a, r)*N(R/(d+B))/N(R/d))
    return left > right


def cover(test, a, r, b, A, R, B, depth=0):
    # Only r <= b is needed. All subdivision coordinates are exact rationals.
    if r > B:
        return 0
    R, b = min(R, B), max(b, r)
    if test(a, r, b, A, R, B):
        return 1
    assert depth < 65, (a, r, b, A, R, B)
    lo, hi = [a, r, b], [A, R, B]
    j = max(range(3), key=lambda i: (hi[i]-lo[i])/(a+lo[i]))
    mid = (lo[j]+hi[j])/2
    left, right = hi.copy(), lo.copy()
    left[j] = right[j] = mid
    return (cover(test, *lo, *left, depth+1)
            + cover(test, *right, *hi, depth+1))


def curvature(t, w, T, U):
    if not w:
        return second(t)*f(T)*(U+f(T))**2 < bound*(p(t)-f(U)/U)*f(t)
    diff = min((p(t+U)-p(t)).upper(), (U*second(t)).upper())
    return (diff*f(T)*(f(w)/w**2)*(U+f(T))**2
            < bound*(f(t+w)-f(t)-f(w))*f(t+w))


def curvature_cover(t, w, T, U, depth=0):
    if curvature(t, w, T, U):
        return 1
    assert depth < 50, (t, w, T, U)
    if (T-t)/t > (U-w)/(1+w):
        mid = (T+t)/2
        return (curvature_cover(t, w, mid, U, depth+1)
                + curvature_cover(mid, w, T, U, depth+1))
    mid = (U+w)/2
    return (curvature_cover(t, w, T, mid, depth+1)
            + curvature_cover(t, mid, T, U, depth+1))


def main():
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    polynomial_checks()
    assert f(1) > Q(3, 5) and p(8) > Q(99, 100)
    assert f(1) < Q(61, 100) and f(9)-f(8)-f(1) > Q(38, 100)
    print("Polynomial and endpoint checks passed.")
    for i in range(1, 65):
        # Partition each octave of a for the unbounded b check.
        for j in range(1, 12):
            step = Q(1, 64*2**j)
            chord_tail((63+i)*step, (64+i)*step)
    print("Chord boxes", sum(cover(chord, Q(1, 2**i), Q(0), Q(0),
                                   Q(2, 2**i), Q(64), Q(64)) for i in range(1, 12)))
    edges = list(map(Q, [1, Q(5, 4), 2, 4, 8, 16, 32, 64]))
    print("Moment boxes", sum(cover(moment, a, Q(0), Q(0), A, Q(7, 2), Q(7, 2))
                              for a, A in zip(edges, edges[1:])))
    for i in range(1024, 8192):
        t, T = Q(i, 1024), Q(i+1, 1024)
        assert (1-p(t))*f(T)*(1+f(T)/1024)**2 < bound*(f(t+1024)-f(t)-f(1024))
    print("Curvature boxes", sum(curvature_cover(Q(t), Q(0), Q(2*t), Q(1024))
                                 for t in (1, 2, 4)))


if __name__ == '__main__':
    main()
