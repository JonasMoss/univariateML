#!/usr/bin/env python3
"""Arithmetic checks for exact ties of the all-free beta-binomial (README.md).

Exact arithmetic (Fraction, int) decides every assertion. SciPy's LP only proposes
certificates (Farkas vectors, vertices), which are then rounded and verified exactly.
Needs numpy, scipy, sympy and mpmath. Runs in well under a minute.
"""
from fractions import Fraction as Q
from math import comb, prod
import numpy as np
from scipy.optimize import linprog
from mpmath import iv
import sympy


def rising(a, k):
    return prod((a + j for j in range(k)), start=Q(1))


def bb(x, N, a, b):
    return comb(N, x) * rising(a, x) * rising(b, N - x) / rising(a + b, N)


def harm(a, k):  # psi(a+k)-psi(a)
    return sum((Q(1) / (a + j) for j in range(k)), Q(0))


def scores(xs, N, a, b):
    """Rows of the two mean-score equations at size N, as exact rationals."""
    c = harm(a + b, N)
    return [[harm(a, x) - c for x in xs], [harm(b, N - x) - c for x in xs]]


def factor(n):
    out, p = {}, 2
    while p * p <= n:
        while n % p == 0:
            out[p] = out.get(p, 0) + 1
            n //= p
        p += 1
    if n > 1:
        out[n] = out.get(n, 0) + 1
    return out


def val(q):
    v = dict(factor(q.numerator)) if q.numerator > 1 else {}
    for p, e in (factor(q.denominator).items() if q.denominator > 1 else []):
        v[p] = v.get(p, 0) - e
    return v


# 1. The ratio of the mean-matched adjacent pair (2m, m-1, m-1) -> (2m+1, m, m+1).
def rho(m, x):
    return Q((2*m + 1) * (m - 1 + x) * (3*m - 1 - x) * (3*m - x) * (3*m + 1 - x),
             2*m * (m - 1) * (4*m - 1) * (4*m + 1) * (2*m + 1 - x))


for m in (2, 3, 6, 11, 20):
    for x in range(2 * m + 1):
        assert bb(x, 2*m + 1, Q(m), Q(m + 1)) / bb(x, 2*m, Q(m - 1), Q(m - 1)) == rho(m, x)
print('ratio formula: exact on m in {2,3,6,11,20}')


# 2. No integer histogram on {0..2m} gives the two fits equal likelihood, 3 <= m <= M.
def no_equal_height(V):
    """V: list of valuation dicts, one per support point. Returns True if it is proved
    that no nonzero n >= 0 has sum_x n_x V_x = 0 (exact certificate), else False."""
    act = set(range(len(V)))
    while True:  # a prime with one sign on the active set forces those n_x = 0
        sign = {}
        for x in act:
            for p, e in V[x].items():
                if e:
                    sign.setdefault(p, set()).add(e > 0)
        bad = {p for p, s in sign.items() if len(s) == 1}
        drop = {x for x in act if any(V[x].get(p, 0) for p in bad)}
        if not drop:
            break
        act -= drop
    act = sorted(act)
    if not act:
        return True
    if any(not V[x] for x in act):  # rho_x = 1: a one-point equal-height histogram
        return False
    primes = sorted({p for x in act for p in V[x]})
    A = np.array([[V[x].get(p, 0) for p in primes] for x in act], float)
    # Farkas: y with A y >= 1 on every active point.
    r = linprog(np.zeros(len(primes)), A_ub=-A, b_ub=-np.ones(len(act)),
                bounds=[(-1e4, 1e4)] * len(primes), method='highs')
    if r.status != 0:
        return False
    y = [Q(round(v * 10**6), 10**6) for v in r.x]
    return all(sum(V[x].get(p, 0) * yp for p, yp in zip(primes, y)) > 0 for x in act)


M = 150
for m in range(3, M + 1):
    assert no_equal_height([val(rho(m, x)) for x in range(2 * m + 1)]), m
print(f'no equal-height integer histogram for the adjacent pair, 3 <= m <= {M}')


# 3. For real weights the same pair at m = 6 is a stationary tie: two integer histograms,
#    each stationary at BOTH fits, with likelihood ratio > 1 and < 1. The segment between
#    them gives a real-weight tie of two stationary points (not proved global).
N, a, b, N2, a2, b2 = 12, Q(5), Q(5), 13, Q(6), Q(7)
xs = list(range(N + 1))
S = scores(xs, N, a, b) + scores(xs, N2, a2, b2)
R = [bb(x, N2, a2, b2) / bb(x, N, a, b) for x in xs]
lr = np.log([float(r) for r in R])
Sf = np.array([[float(v) for v in row] for row in S])


def vertex(sign):
    r = linprog(sign * lr, A_eq=np.vstack([Sf, np.ones(len(xs))]), b_eq=[0] * 4 + [1], method='highs')
    sup = [i for i in range(len(xs)) if r.x[i] > 1e-9]
    # exact kernel on the support
    K = sympy.Matrix([[S[k][i] for i in sup] for k in range(4)]).nullspace()
    assert len(K) == 1
    v = K[0] * sympy.lcm([t.q for t in K[0]])
    v = v if all(t >= 0 for t in v) else -v
    n = [0] * len(xs)
    for i, t in zip(sup, v):
        assert t > 0
        n[i] = int(t)
    return n


for sign, want in ((-1, 1), (1, -1)):
    n = vertex(sign)
    assert all(sum(row[i] * n[i] for i in xs) == 0 for row in S)
    # interval enclosure of sum n_x log R_x (mpmath interval arithmetic)
    iv.prec = 200
    ll = sum((n[i] * iv.log(iv.mpf(R[i].numerator) / R[i].denominator) for i in xs if n[i]), iv.mpf(0))
    assert (ll.a > 0) if want > 0 else (ll.b < 0)
    print('histogram', {i: n[i] for i in xs if n[i]}, 'stationary at both fits, log(L13/L12) in',
          [float(ll.a), float(ll.b)])
