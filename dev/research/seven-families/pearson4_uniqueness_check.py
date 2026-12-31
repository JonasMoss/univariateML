"""Symbolic checks behind pearson4-uniqueness.md (sympy)."""
import sympy as sp

x = sp.symbols("x", real=True)
l1, l2, n1, n2 = sp.symbols("l1 l2 n1 n2", real=True)
a1, a2, q1, q2 = sp.symbols("a1 a2 q1 q2", positive=True)


def num(l, a, q, n):
    return 2 * q * (x - l) + n * a


def den(l, a):
    return (x - l) ** 2 + a**2


# The score is the derivative of the log kernel.
z = (x - l1) / a1
kernel = -q1 * sp.log(1 + z**2) - n1 * sp.atan(z)
assert sp.simplify(sp.diff(kernel, x) + num(l1, a1, q1, n1) / den(l1, a1)) == 0

# Degree three with leading coefficient 2 (q1 - q2), degree two at equal power.
diff = sp.expand(num(l1, a1, q1, n1) * den(l2, a2) - num(l2, a2, q2, n2) * den(l1, a1))
p = sp.Poly(diff, x)
assert p.degree() == 3 and sp.expand(p.LC() - 2 * (q1 - q2)) == 0
assert sp.Poly(diff.subs(q2, q1), x).degree() == 2

# Three common levels do occur, so four is needed by this argument.
s = {l1: 0, a1: 1, q1: 2, n1: 0, l2: 0, a2: 2, q2: 3, n2: 0}
roots = sp.real_roots(sp.Poly(diff.subs(s), x))
assert len(set(roots)) == 3, roots
print("pearson4: score, degree and three-level example verified; common levels", roots)
