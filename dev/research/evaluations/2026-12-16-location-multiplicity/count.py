"""Fixed-width location multiplicities via rational matrix and sign operations.

Python 3 with SymPy. The location polynomial and its critical values are
never solved for in count(). Root isolation appears only in the test oracle.
"""
from math import prod

from sympy import Matrix, Poly, QQ, Rational as Q, discriminant, symbols

x, y = symbols("x y")


def variations(coeffs):
    signs = [1 if c > 0 else -1 for c in coeffs if c]
    return sum(a != b for a, b in zip(signs, signs[1:]))


def signature(coeffs):
    return variations(coeffs) - variations([(-1)**i * c for i, c in enumerate(coeffs)])


def multiply(p, q, modulus):
    return (p * q).rem(modulus)


def power(p, n, modulus):
    value = Poly(1, x, domain=QQ)
    while n:
        if n % 2:
            value = multiply(value, p, modulus)
        p = multiply(p, p, modulus)
        n //= 2
    return value


def patterns(forms, modulus, hermite):
    """Count the sign patterns on the real roots by incremental row selection."""
    unit = Poly(1, x, domain=QQ)
    labels = [()]
    basis = [unit]
    array = Matrix([[1]])
    for form in forms:
        # Reduce full-rank rows on the current columns after each step.
        candidates = [label + (s,) for label in labels for s in (-1, 0, 1)]
        rows = []
        weights = []
        for i, weight in enumerate(basis):
            for j in range(3):
                rows.append([array[i, k] * s**j
                             for k in range(len(labels)) for s in (-1, 0, 1)])
                weights.append(weight)
                weight = multiply(weight, form, modulus)
        expanded = Matrix(rows)
        queries = Matrix([signature(hermite(w).charpoly().all_coeffs())
                          for w in weights])
        counts = expanded.inv() * queries
        live = [i for i, n in enumerate(counts) if n]
        assert live and all(counts[i].is_Integer and counts[i] > 0 for i in live)
        labels = [candidates[i] for i in live]
        array = expanded[:, live]
        pivots = array.T.rref()[1]
        basis = [weights[i] for i in pivots]
        array = array[list(pivots), :]
    return [(label, counts[i]) for label, i in zip(labels, live)]


def count(data, width_squared=1):
    """Input distinct rational levels mapped to positive integer frequencies."""
    assert data and all(type(n) is int and n > 0 for n in data.values())
    assert width_squared > 0
    factors = {a: (x-a)**2 + width_squared for a in data}
    score = sum(n * (x-a) * prod(factors[b] for b in data if b != a)
                for a, n in data.items())
    s = Poly(score, x, domain=QQ).monic()
    d = s.degree()
    p = Poly(1, x, domain=QQ)
    for a, n in data.items():
        p = multiply(p, power(Poly(factors[a], x, domain=QQ), n, s), s)

    # Traces of powers of the multiplication-by-x companion matrix.
    C = Matrix(d, d, lambda i, j: -s.nth(i) if j == d-1 else int(i == j+1))
    traces = [d]
    Ck = C
    for _ in range(3*d - 3):
        traces.append(Ck.trace())
        Ck *= C

    def H(q):
        coeffs = [q.nth(i) for i in range(d)]
        h = [sum(c * traces[i+j] for j, c in enumerate(coeffs))
             for i in range(2*d-1)]
        return Matrix(d, d, lambda i, j: h[i+j])

    H0 = H(Poly(1, x, domain=QQ))
    H1 = H(p)
    H2 = H(multiply(p, p, s))
    forms = []
    # First use a scalar indeterminate y, then substitute P modulo s.
    for M in [y*H0-H1, y**2*H0-2*y*H1+H2]:
        for c in M.charpoly().all_coeffs()[1:]:
            q = Poly(0, x, domain=QQ)
            for b in Poly(c, y, domain=QQ).all_coeffs():
                q = multiply(q, p, s) + b
            forms.append(q)
    distribution = {}
    for label, m in patterns(forms, s, H):
        value = signature((1,) + label[:d]) + signature((1,) + label[d:])
        assert value % 2 == 0 and value >= 0
        distribution[value//2] = distribution.get(value//2, 0) + m
    # Each nonempty group has rank equal to the total size of earlier groups.
    previous = 0
    for rank in sorted(distribution):
        assert previous == rank
        previous += distribution[rank]
    assert previous == signature(H0.charpoly().all_coeffs())
    return distribution[0]


def check():
    # An exact elimination for the three-winner example, in z=x^2 and t.
    t, z = symbols("t z")
    f = (z+1)*((z+1+t)**2-4*z*t)**2
    q = Poly(f-f.subs(z, 0), z).exquo(Poly(z, z, domain="ZZ[t]"))
    D = 256*t**5-1973*t**4-7292*t**3-4310*t**2-1100*t-125
    assert (discriminant(q.as_expr(), z) + (1+t)**4*D).expand() == 0
    assert D.subs(t, 10) < 0 < D.subs(t, 11)
    assert f.subs({t:16, z:16}) < f.subs({t:16, z:0})
    print("three-winner discriminant verified")

    # Includes a flat minimum and a nonreal pair of critical points
    # whose product is lower than the best real value.
    for data, a2, wanted in [({2:1}, 1, 1), ({-1:1, 1:1}, 1, 1),
                             ({-2:1, 2:1}, 1, 2), ({-2:1, 2:2}, 1, 1),
                             ({-1:2, 0:1, 1:2}, Q(1,10), 1),
                             ({-1:2, 0:1, 1:2}, Q(1,11), 2),
                             ({-5:1, 5:1}, 9, 2), ({-1:1, 1:1}, 4, 1)]:
        assert count(data, a2) == wanted
    print("eight direct counts verified")

    # Four distinct levels. The derivative in z=x^2 is cubic with one
    # real root. Its sign at zero gives either a reflected pair or zero.
    for b in (1, 2, 3, 5):
        f = prod((z+i*i+b)**2 - 4*i*i*z for i in (1, 5))
        derivative = f.diff(z)
        assert discriminant(derivative, z) < 0
        wanted = 2 if derivative.subs(z, 0) < 0 else 1
        assert count({-5:1, -1:1, 1:1, 5:1}, b) == wanted
    print("four cubic comparisons on four levels verified")

    # Independent oracle. Compare counts by computing the exact real
    # roots of the derivative in the squared location variable.
    for m in [1, 2, 3]:
        for t in [1, 2, 4, 7, 12, 14]:
            # Scale width to avoid irrational levels.
            f = (z+1)*((z+1+t)**2-4*z*t)**m
            stationary = Poly(f.diff(z), z).real_roots()
            candidates = [0] + [r for r in stationary if r > 0]
            heights = [f.subs(z, r).expand() for r in candidates]
            best = min(heights)
            wanted = sum(1 if r == 0 else 2 for r, h in zip(candidates, heights)
                         if h == best)
            assert count({-1:m, 0:1, 1:m}, Q(1,t)) == wanted
    print("18 comparisons with real-root oracle verified")


if __name__ == "__main__":
    check()
