"""Checks for ../2026-12-25-gamma-ratios.md. Needs mpmath and sympy. Run: python3 check.py

1. Stirling coefficients and shift equations used in the independence proof.
2. The sharp degree-one bound: sign of the last Wronskian and an example with three roots.
3. The eliminant for the beta prime example on two levels.
4. A beta prime sample with exactly three stationary fits, proved by interval arithmetic.
"""
import sympy as sp
from mpmath import mp, iv, mpf

mp.dps = 35
iv.dps = 20


def R(x, a): return mp.gammaprod([x + a], [x])
def D(x, a, j=0): return mp.psi(j, x + a) - mp.psi(j, x)


def expansions():
    for a in (mpf(1)/3, mpf("0.7"), mpf("2.5")):
        x = mpf(10)**6
        assert abs(R(x, a)/x**a - 1 - a*(a - 1)/(2*x)) < 10/x**2
        assert abs(D(x, a) - a/x + a*(a - 1)/(2*x**2)) < 10/x**3
        assert abs(R(mpf(2) + 1, a) - (2 + a)/2*R(mpf(2), a)) < mpf(10)**-30


def degree_one():
    def last(x, a):
        r, d0, d1, d2 = R(x, a), D(x, a), D(x, a, 1), D(x, a, 2)
        d3 = D(x, a, 3)
        r2 = r*(d0**2 + d1)
        r3 = r*(d0**3 + 3*d0*d1 + d2)
        return r2, r2*d3 - r3*d2
    for a in (mpf(1)/50, mpf(1)/3, mpf(1)/2, mpf("0.98")):
        for i in range(-20, 21):
            r2, w = last(mp.e**(mpf(i)/2), a)
            assert r2 < 0 < w
    a = mpf(1)/3
    pts = [mpf(1)/2, mpf(2), mpf(9)]
    c = mp.lu_solve(mp.matrix([[1, p, R(p, a)] for p in pts]), mp.matrix([-D(p, a) for p in pts]))
    f = lambda x: c[0] + c[1]*x + c[2]*R(x, a) + D(x, a)
    grid = [f(mp.e**(mpf(i)/50 + mpf(1)/777)) for i in range(-400, 401)]
    assert sum(u*v < 0 for u, v in zip(grid, grid[1:])) == 3


def eliminant():
    s, x, z = sp.symbols("s x z")
    a, w, y = sp.Rational(1, 3), (2, 3), (1, 7)
    n, k = sum(w), len(y)
    Q = sp.prod([s + v for v in y])
    A1 = sp.cancel(sum(p*v/(s + v) for p, v in zip(w, y))*Q)
    A2 = sp.cancel(sum(p*v/(s + v)**2 for p, v in zip(w, y))*Q**2)
    P = sp.Poly(sp.resultant(sp.expand((x + a)*A1 - a*n*Q), sp.expand(a*n**2*s*A2*Q*z + A1**3), s), x, z)
    assert not P.is_zero and P.degree(z) <= k and P.degree(x) <= 3*k - 1
    print("eliminant on two levels: degree", P.degree(x), "in x and", P.degree(z), "in D'")


# Beta prime with shape1 = 1/3 held: levels and counts.
Y, W = (1, 16, 608, 3040), (5, 1, 3, 1)
N = sum(W)
A = iv.mpf(1)/3


def hull(lo, hi): return iv.mpf([lo.a, hi.b])


def ratio_derivatives(x):
    """Enclose D and D' at a point interval, from 1/t + 1/2 <= 1/(1-exp(-t)) <= 1/t + 1/2 + t/12."""
    d = e = iv.mpf(0)
    for j in range(8):
        p, q = x + j, x + j + A
        d += 1/p - 1/q
        e -= 1/p**2 - 1/q**2
    p, q, u = x + 8, x + 8 + A, iv.mpf([0, 1])
    d += iv.log(q/p) + (1/p - 1/q)/2 + u*(1/p**2 - 1/q**2)/12
    e -= (1/p - 1/q) + (1/p**2 - 1/q**2)/2 + u*(1/p**3 - 1/q**3)/6
    return d, e


def pieces(s):
    T = sum(w*y/(s + y) for w, y in zip(W, Y))
    U = sum(w*y/(s + y)**2 for w, y in zip(W, Y))
    L = sum(w*iv.log(1 + y/s) for w, y in zip(W, Y))
    x = A*(N - T)/T
    return T, U, L, *ratio_derivatives(x)


def enclose(lo, hi):
    """G and G' on [lo, hi]. Each piece is monotone in s, so its end values enclose it."""
    s0, s1 = iv.exp(iv.mpf(lo)), iv.exp(iv.mpf(hi))
    T0, U0, L0, d0, e0 = pieces(s0)
    T1, U1, L1, d1, e1 = pieces(s1)
    T, U, L, d, e = hull(T1, T0), hull(U1, U0), hull(L1, L0), hull(d1, d0), hull(e0, e1)
    return N*d - L, N*N*A*U/T**2*e + T/hull(s0, s1)


def sign(z): return 1 if z.a > 0 else -1 if z.b < 0 else 0


def stationary():
    lo, hi = -8, 13
    # s <= exp(lo): G >= T^2/(A (N-T)) - L with N-T <= s B, and s L(s) increases there.
    s = iv.exp(iv.mpf(lo))
    T, _, L, _, _ = pieces(s)
    B = sum(iv.mpf(w)/y for w, y in zip(W, Y))
    assert (T**2/(A*B) - s*L).a > 0
    # s >= exp(hi): the bound on G/(n v^2) in the note increases with v = 1/s.
    v = iv.exp(-iv.mpf(hi))
    m = [iv.mpf(sum(w*y**i for w, y in zip(W, Y)))/N for i in range(4)]
    r = 1 - m[1]*v
    bound = (-m[2]/2 + m[3]*v + m[1]**2*(iv.mpf(1)/2 + 1/(2*A*r)) + m[1]**3*v/(3*r)
             + m[1]**2/(12*A**2)*(1/r**2 - 1))
    assert bound.b < 0
    stack, cells = [(mpf(lo), mpf(hi))], []
    while stack:
        p, q = stack.pop()
        g, h = enclose(p, q)
        if sign(g) or sign(h):
            cells.append((p, q, sign(g), sign(h)))
        else:
            assert q - p > mpf(10)**-6, "undecided cell"
            stack += [((p + q)/2, q), (p, (p + q)/2)]
    # Merge neighbours with the same known sign of G, or of G' where G is undecided. A merged
    # cell of the second kind has one root if the signs of G on its two sides differ, else none.
    runs = [[mpf(lo), mpf(lo), 1, 0]]
    for p, q, g, h in cells:
        if runs[-1][2] == g and (g or runs[-1][3] == h): runs[-1][1] = q
        else: runs.append([p, q, g, h])
    roots = []
    for before, run, after in zip(runs, runs[1:], runs[2:]):
        if not run[2]:
            assert before[2] and after[2]
            if before[2] != after[2]: roots.append((run[0], run[1]))
    assert runs[-1][2] == -1
    assert len(roots) == 3
    print("beta prime sample: exactly", len(roots), "stationary fits,", len(cells), "cells")
    a = mpf(1)/3
    def point(s):
        T = sum(w*y/(s + y) for w, y in zip(W, Y))
        return a*(N/T - 1)
    def score(u):
        s = mp.e**u; x = point(s)
        return N*D(x, a) - sum(w*mp.log1p(y/s) for w, y in zip(W, Y))
    def height(s, x):
        return sum(w*((a - 1)*mp.log(y/s) - mp.log(s) - (a + x)*mp.log1p(y/s)) for w, y in zip(W, Y)) + N*(
            mp.loggamma(a + x) - mp.loggamma(a) - mp.loggamma(x))
    for p, q in roots:
        u = mp.findroot(score, (p, q), solver="anderson"); s = mp.e**u; x = point(s)
        print("  scale %s  shape2 %s  log likelihood %s" % tuple(mp.nstr(t, 9) for t in (s, x, height(s, x))))
    b = mpf(sum(w*y for w, y in zip(W, Y)))/N/a
    face = sum(w*((a - 1)*mp.log(y) - y/b) for w, y in zip(W, Y)) - N*(a*mp.log(b) + mp.loggamma(a))
    print("  gamma limit log likelihood", mp.nstr(face, 9))


if __name__ == "__main__":
    expansions(); degree_one(); eliminant(); stationary()
    print("all checks pass")
