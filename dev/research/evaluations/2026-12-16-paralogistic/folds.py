"""Enclose the critical two-level paralogistic frequency and log spacing.

SymPy supplies exact derivatives. All numerical evaluation uses mpmath.iv.
Run with Python 3, mpmath and sympy.
"""
from functools import lru_cache

import sympy as sp
from mpmath import iv


def equations():
    inputs = u, L, R = sp.symbols("u L R")
    m = 1-u
    w = u*(1+m*u*(L-R))
    x = m*u*L/(1+m*u*(L-R))
    y = u**2*R/(1+u**2*(R-L))
    Q, N = L*(1-x), R*(1-y)
    z = u*sp.log((1-x)*(1-y)/(x*y))
    D = u/m*(-w*sp.log(1-x)-(1-w)*sp.log(y))+z*(1-u**2*L-m*u*R)
    P = 2*(Q+N)+2*z*L*(1-u**2*L)*(1-x-y)+z**2*Q*N
    jac = sp.Matrix([D, P, w]).jacobian(inputs)
    # Keep the determinant factored so its derivatives stay small.
    turn = sum(jac[0, i]*(jac[1, j]*jac[2, k]-jac[2, j]*jac[1, k])
               for i, j, k in ((0, 1, 2), (1, 2, 0), (2, 0, 1)))
    system = sp.Matrix([D-2, P-1, turn])
    return inputs, system, system.jacobian(inputs), (w, m*z/u**2, x, y)


def evaluator(inputs, point):
    values = dict(zip(inputs, point))

    @lru_cache(None)
    def evaluate(expr):
        if expr in values:
            return values[expr]
        if expr.is_Rational:
            return iv.mpf(int(expr.p))/int(expr.q)
        if expr.is_Add:
            return sum(map(evaluate, expr.args))
        if expr.is_Mul:
            result = iv.mpf(1)
            for arg in expr.args:
                result *= evaluate(arg)
            return result
        if expr.is_Pow and expr.exp.is_Integer:
            return evaluate(expr.base)**int(expr.exp)
        if expr.func == sp.log:
            return iv.log(evaluate(expr.args[0]))
        raise ValueError(expr)

    return evaluate


def certify():
    iv.dps = 60
    inputs, system, derivative, outputs = equations()
    point = list(map(iv.mpf, [
        '0.13635562533720882407260150325077669',
        '0.07330652487314511908567029188633772',
        '0.31175365515003858897610805411937266',
    ]))
    radius = iv.mpf('1e-25')
    errors = iv.matrix([iv.mpf([-1, 1])*radius for _ in point])
    center = evaluator(inputs, point)
    box = evaluator(inputs, [v+e for v, e in zip(point, errors)])
    f = iv.matrix([center(expr) for expr in system])
    j = iv.matrix([[box(expr) for expr in row] for row in derivative.tolist()])
    # Enclose the inverse of the central Jacobian by cofactors.
    rows = [[center(expr) for expr in row] for row in derivative.tolist()]
    adj = iv.matrix(3)
    for i in range(3):
        for jcol in range(3):
            r, s = (jcol+1) % 3, (jcol+2) % 3
            p, q = (i+1) % 3, (i+2) % 3
            adj[i, jcol] = rows[r][p]*rows[s][q]-rows[r][q]*rows[s][p]
    det = sum(rows[0][i]*adj[i, 0] for i in range(3))
    assert abs(det) > 0
    inverse = adj/det
    image = (iv.eye(3)-inverse*j)*errors-inverse*f
    assert all(abs(v) < radius for v in image)
    w, spacing, x, y = map(box, outputs)
    assert x > 0 and y > 0 and x+y < 1
    assert iv.mpf('0.13252673288818') < w < iv.mpf('0.13252673288819')
    assert iv.mpf('62.47587487392') < spacing < iv.mpf('62.47587487393')
    print('critical frequency', w)
    print('critical log spacing', spacing)


if __name__ == '__main__':
    certify()
