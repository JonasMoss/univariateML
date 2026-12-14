"""Deterministic examples for nested.md and nested-location.md, standard library."""

from fractions import Fraction
from itertools import accumulate, product
from math import exp, log


def subsets(n):
    return [frozenset(i for i in range(n) if mask & (1 << i))
            for mask in range(1 << n)]


def check_certificates():
    # Different scales at two labels with the same target. A larger report
    # can retain a target while ceasing to succeed at one of those labels.
    targets = (0, 0, 1, 3)
    scales = (4, 1, 1, 2)
    widths = (1, 3, 6)
    weights = ((4, 1, 1, 1), (1, 1, 4, 7), (1, 2, 3, 4))
    labels = subsets(len(targets))
    reports = set(frozenset(targets[i] for i in s) for s in labels)

    def success(c, report):
        diameter = max(report) - min(report) if report else 0
        return frozenset(i for i, t in enumerate(targets)
                         if t in report and diameter * scales[i] <= c)

    def reward(marks):
        return sum(sum(row[i] for i in mark) for row, mark in zip(weights, marks))

    def feasible(marks):
        for k, mark in enumerate(marks):
            earlier = frozenset().union(*marks[:k+1])
            if any(scales[i] * abs(targets[j]-targets[l]) > widths[k]
                   for i in mark for j in earlier for l in earlier):
                return False
        return True

    actual = []
    for a, b, c in product(reports, repeat=3):
        if a <= b <= c:
            marks = tuple(map(success, widths, (a, b, c)))
            assert feasible(marks)
            actual.append(reward(marks))
    good = [m for m in product(labels, repeat=3) if feasible(m)]
    for marks in good:
        report = set()
        for w, mark in zip(widths, marks):
            report.update(targets[i] for i in mark)
            assert mark <= success(w, report)
    value = max(actual)
    assert value == max(map(reward, good))
    restricted = max(reward(m) for m in good if m[0] <= m[1] <= m[2])
    assert restricted < value
    print(f"Weighted nested success {value}, requiring nested marks {restricted}")


def interval_masses(cells, w):
    cumulative = list(accumulate(cells, initial=0))
    return [b-a for a, b in zip(cumulative, cumulative[w:])]


def reachable(cells, widths):
    left = None
    for w in widths:
        masses = interval_masses(cells, w)
        best = max(masses)
        winners = {j for j, mass in enumerate(masses) if mass == best}
        if left is None:
            left = winners
        else:
            left = {j for j in winners if any(j <= i <= j+w-prev for i in left)}
        prev = w
    return left


def check_windows():
    # Grid evaluations of the discontinuous density and of triangular bumps.
    assert 0 in reachable([3]*12+[1]*12+[2]*12, range(1, 37))
    for v, w in ((40, 80), (80, 88), (16, 160)):
        cells = [0] * (5*w)
        for middle, weight in ((w, 4), (4*w, 3), (4*w+(v+w)//2, 3)):
            # Integrals of two halves of each triangle (half-width one grid cell).
            cells[middle-1] = cells[middle] = Fraction(weight, 20)
        assert sum(cells) == 1
        short = interval_masses(cells, v)
        long = interval_masses(cells, w)
        separate = max(short) + max(long)
        joint = max(mass + max(short[l:l+w-v+1]) for l, mass in enumerate(long))
        assert (separate-joint)/2 == Fraction(1, 20)
        assert not reachable(cells, (v, w))
        # On an interval with a constant baseline plus a small signal,
        # separate and nested full-width objectives differ linearly.
        for sigma in (Fraction(1, 10), Fraction(1, 1000)):
            a = [v + sigma*x for x in short]
            b = [w + sigma*x for x in long]
            combined = max(y + max(a[l:l+w-v+1]) for l, y in enumerate(b))
            assert (max(a)+max(b)-combined)/2 == sigma/20
    print("Interval recursion and 0.05 conditional loss on three grids verified")


def check_poisson():
    R = 4
    for a in (1.1, 1.5, 1.9):
        for points in ((), (0.01, 0.03, 1.5, 3.99), (1, 2, 3)):
            values = []
            for i in range(800):
                x = (i+0.5)/100
                # C=a. Compare first arrival times conditional process density
                # with the simplified expression up to a fixed factor.
                first = a*x**(a-1)*exp(-x**a)
                rest = exp(x**a-(x+R)**a)
                for s in points:
                    rest *= a*(x+s)**(a-1)
                logf = (a-1)*(log(x)+sum(log(x+s) for s in points))-(x+R)**a
                assert abs(log(first*rest)-(1+len(points))*log(a)-logf) < 1e-12
                values.append(logf)
            assert all(2*y >= x+z for x, y, z in zip(values, values[1:], values[2:]))
            # Quantize for exact comparisons of discrete interval masses.
            peak = max(values)
            cells = [round(10**14*exp(y-peak)) for y in values]
            assert reachable(cells, (1, 5, 20, 40, 80, 160, 250))
    print("Poisson likelihood cancellation, log-concavity and nesting on nine grids verified")


if __name__ == "__main__":
    check_certificates()
    check_windows()
    check_poisson()
