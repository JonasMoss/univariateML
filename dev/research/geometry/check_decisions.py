"""Deterministic checks for the random interval in decisions.md (Python 3)."""

from fractions import Fraction
from math import exp, expm1, log, log1p, sqrt


def gap_counts(q, available):
    """Distribution of min(floor(E / spacing), available), q = exp(-spacing)."""
    return [(1 - q) * q**i for i in range(available)] + [q**available]


def grid_error(m, k, q):
    # Average posterior error over truths and the numbers of covered neighbors.
    error = Fraction(0)
    for truth in range(m):
        left = gap_counts(q, truth)
        right = gap_counts(q, m - 1 - truth)
        assert sum(left) == sum(right) == 1
        for i, pi in enumerate(left):
            for j, pj in enumerate(right):
                count = 1 + i + j
                error += pi * pj * Fraction(max(count - k, 0), count)
    return error / m


def check_grids():
    cases = 0
    for q in (Fraction(1, 3), Fraction(4, 5), Fraction(99, 100)):
        for m in range(1, 11):
            for k in range(1, m + 2):
                expected = Fraction(max(m - k, 0), m) * q**k
                assert grid_error(m, k, q) == expected
                cases += 1
    print(f"Exact finite-prior comparisons passed on {cases} grids")


def check_diameter(alpha):
    c2 = -log(alpha)
    print(f"Coverage {1-alpha:.2%}, limiting diameter constant {sqrt(c2):.8f}")
    assert abs(exp(-c2) - alpha) < 1e-14
    print("n      lower bound   midpoint upper bound at full cap")
    for n in (10, 100, 1000, 100000):
        width = -n * log1p(-c2 / n)
        assert width < n
        assert abs(n * (-expm1(-width / n)) - c2) < 1e-13
        upper = exp(-width)
        lower = (1 - width / n) * upper
        assert 0 < lower < upper < alpha
        print(f"{n:<7d}{lower:.8f}    {upper:.8f}")


if __name__ == "__main__":
    check_grids()
    check_diameter(0.05)
