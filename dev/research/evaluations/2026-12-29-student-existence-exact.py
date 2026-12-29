"""Rational witnesses for #134 and regression checks on the numerical rule."""
from fractions import Fraction as Q
from itertools import combinations
from pathlib import Path
import runpy


def log_upper(z):
    assert z > 0
    return (z-1/z)/2 if z >= 1 else 2*(z-1)/(z+1)


def log_lower(z):
    # 2^k <= z < 2^(k+1), with 2/3 <= log 2 <= 3/4.
    k = z.numerator.bit_length() - z.denominator.bit_length()
    if Q(2)**k > z:
        k -= 1
    return min(Q(2*k, 3), Q(3*k, 4))


def weights(data, cross=False):
    n = len(data)
    centered = [t-Q(sum(data), n) for t in data]
    var = sum(t*t for t in centered)/n
    v = [t*t/var-1 for t in centered]
    edges = list(combinations(range(n), 2))
    p = [(data[j]-data[i])**2/(var*n*n) for i, j in edges]
    b = [((j-i)*(n-j+i))**2 for i, j in edges]
    if cross:
        assert n == 4
        b = [int(i < 2 <= j) for i, j in edges]
    b = [Q(t, sum(b)) for t in b]
    for i in range(n):
        assert sum(t for edge, t in zip(edges, p) if i in edge) == (2+v[i])/n
        assert sum(t for edge, t in zip(edges, b) if i in edge) == Q(2, n)
    return v, p, b


def panel(data, left, right, mix, cross=False):
    v, p, b = weights(data, cross)
    q = [(1-mix)*a+mix*t for a, t in zip(p, b)]
    div = sum(r*log_upper(r/a) for r, a in zip(q, p) if r)
    slacks = []
    for x in (left, right):
        if x == 0:
            assert mix == 0
            cost = sum(t*t for t in v)/(2*len(data))
        elif x == 1:
            assert mix == 1
            cost = div
        else:
            u = [1-x*(1-mix)*t/(1-x) for t in v]
            assert min(u) > 0 and sum(u) == len(data)
            entropy = sum(t*log_upper(t) for t in u)/len(data)
            cost = div/x + (1-x)*entropy/x**2
        slacks.append(1-x/6-x**3/20-cost)
    return min(slacks)


def main():
    study = runpy.run_path(str(Path(__file__).with_name("2026-12-29-student-existence.py")))
    classify = study["classify"]
    finite = [0, 1, 2, 3, 30]
    normal = [0, 1, 2, 4]
    missed_finite = [-101, -99, -4, -3, -2, -1, 1, 2, 3, 4, 99, 101]
    missed_normal = [-101, -100, 100, 102]

    v, _, _ = weights(finite)
    assert sum(t*t for t in v) > 2*len(v)
    margins = [panel(normal, Q(i, 4), Q(i+1, 4), Q(m, 4))
               for i, m in enumerate((0, 2, 3, 4))]
    assert min(margins) > Q(1, 50)

    for data in (missed_finite, missed_normal):
        v, p, b = weights(data)
        assert sum(t*t for t in v) < 2*len(v)
        # The x=1 constraint fails independently of the partition.
        assert sum(t*log_lower(t/a) for a, t in zip(p, b)) > Q(47, 60)

    # A different balanced vector certifies this escape. For the finite
    # gap witness see the earlier rational proof in t-cert-data/exact.py.
    assert panel(missed_normal, Q(0), Q(1, 4), Q(0), True) > Q(9, 10)
    assert panel(missed_normal, Q(1, 4), Q(1), Q(1), True) > Q(3, 4)

    for data, result in [(finite, "finite"), (normal, "normal"),
                         (missed_finite, "gap"), (missed_normal, "gap"),
                         ([1, 1, 2, 3, 4], "gap"), ([1, 1, 2, 3], "critical"),
                         ([1, 1, 1, 2], "unbounded"), ([2], "unbounded")]:
        assert classify(data) == result
        assert classify([3-2*t for t in reversed(data)]) == result
    print("Four rational examples and numerical regressions passed.")


if __name__ == "__main__":
    main()
