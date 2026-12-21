#!/usr/bin/env python3
"""Check the formulas in the 2026-12-21 uniqueness audit. Needs numpy, scipy, sympy."""
import numpy as np
import sympy as sp
from scipy.optimize import minimize, minimize_scalar

rng = np.random.default_rng(1)


def slope(height, x, i, h=1e-6):
    up, down = x.copy(), x.copy()
    up[i] += h
    down[i] -= h
    return (height(up) - height(down)) / (2 * h)


# Laplace, join between the first two levels: the equation in t is not an identity.
t, w = sp.symbols('t w', positive=True)
u = (1 - w - 1 / (2 + t)) / w
equation = sp.numer(sp.together(1 - w - u / (1 + u) - w * (1 + t) * u**2))
lead = sp.Poly(equation, t).LC()
assert sp.simplify(lead / (1 - w)**2).is_number and lead != 0
print('Laplace equation: degree', sp.Poly(equation, t).degree(), 'in t, leading term', sp.factor(lead))

# Triangular, top level as mode: eliminating b leaves the stated line.
P, J, d, e, b = sp.symbols('P J d e b', positive=True)     # d, e: distances of the levels from a
root = sp.solve([J / (b - d) - P / d, J / (b - e) - (2 * P + J) / e], [b, e], dict=True)
assert len(root) == 1 and sp.simplify(root[0][e] - d * (1 + J / (2 * P))) == 0
print('triangular line confirmed')


def laplace(x, k, a, b, c):
    return -k.sum() * np.log(a + b) - (k * (np.maximum(c - x, 0) / a + np.maximum(x - c, 0) / b)).sum()


worst = 0
for _ in range(200):
    m = rng.integers(3, 6)
    x, k = np.sort(rng.normal(size=m)), rng.integers(1, 4, m)
    b0 = rng.uniform(max(0, -x[0]) + .2, 4)
    got = slope(lambda y: laplace(y, k, b0 + y[0], b0, y[0]), x, 0)
    worst = max(worst, abs(got - ((k.sum() - k[0]) / b0 - k.sum() / (2 * b0 + x[0]))))
    top = (k * (x - x[0])).sum()
    best = minimize_scalar(lambda s: -laplace(x, k, np.exp(s) + max(0, -x[0]) + x[0], np.exp(s) + max(0, -x[0]), x[0]),
                           bounds=(-12, 8), method='bounded', options={'xatol': 1e-11})
    bb = np.exp(best.x) + max(0, -x[0])
    if -11 < best.x < 7:
        worst = max(worst, abs(top - 2 * k.sum() * bb**2 / (2 * bb + x[0])) / top)
assert worst < 1e-4
print('Laplace gradient and equation (1): largest error', f'{worst:.1e}')

# The known reflected tie: two winners, different gradients.
x, k = np.array([-1, -2.**-10, 2.**-10, 1]), np.array([1, 3, 3, 1])
fits = [minimize(lambda q: -laplace(x, k, *np.exp(q), np.exp(q[0]) - np.exp(q[1])), s, method='Nelder-Mead',
                 options=dict(xatol=1e-11, fatol=1e-14, maxiter=4000)) for s in ([-1, -1.3], [-1.3, -1])]
sides = [np.exp(f.x) for f in fits]
assert abs(fits[0].fun - fits[1].fun) < 1e-8 and abs(sides[0][0] - sides[0][1]) > 1e-5
print('reflected tie: side widths', *(np.round(s, 6) for s in sides), 'so the outer gradients differ')


def knot(y, k, i):
    """Triangular height with lower endpoint 0 held and mode at y[i]."""
    above, n = k[i + 1:].sum(), k.sum()
    base = n * np.log(2) + (k[:i] * np.log(y[:i])).sum() - k[:i].sum() * np.log(y[i])
    if above == 0:
        return base - n * np.log(y[i])

    def loss(s):
        end = y[-1] + np.exp(s)
        return n * np.log(end) - (k[i + 1:] * np.log(end - y[i + 1:])).sum() + above * np.log(end - y[i])
    return base - minimize_scalar(loss, bounds=(-25, 12), method='bounded', options={'xatol': 1e-12}).fun


def direct(y, k):
    def loss(q):
        c, end = q[0], y[-1] + np.exp(q[1])
        if not 0 < c < end:
            return 1e9
        return -(k * np.log(np.where(y <= c, 2 * y / (end * c), 2 * (end - y) / (end * (end - c))))).sum()
    return -min(minimize(loss, [c, s], method='Nelder-Mead',
                         options=dict(xatol=1e-9, fatol=1e-11, maxiter=2000)).fun for c in y for s in (-3, 0, 2))


for _ in range(25):
    m = rng.integers(2, 5)
    y, k = np.cumsum(rng.uniform(.1, 1, m)), rng.integers(1, 4, m)
    assert abs(slope(lambda z: knot(z, k, m - 1), y, m - 1) + (2 * k[:-1].sum() + k[-1]) / y[-1]) < 1e-4
    assert direct(y, k) <= max(knot(y, k, i) for i in range(m)) + 1e-6
    for i in range(m - 1):                                   # own-level derivative at an inner mode
        n, above = k.sum(), k[i + 1:].sum()
        r = minimize_scalar(lambda s: n * np.log(y[-1] + np.exp(s))
                            - (k[i + 1:] * np.log(y[-1] + np.exp(s) - y[i + 1:])).sum()
                            + above * np.log(y[-1] + np.exp(s) - y[i]), bounds=(-25, 12), method='bounded',
                            options={'xatol': 1e-12})
        end = y[-1] + np.exp(r.x)
        assert abs(slope(lambda z: knot(z, k, i), y, i) - (above / (end - y[i]) - k[:i].sum() / y[i])) < 1e-3
print('triangular heights and gradients confirmed')
