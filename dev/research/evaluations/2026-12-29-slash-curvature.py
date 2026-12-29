"""Exact finite checks for 2026-12-29-slash-curvature.md (#125)."""

from fractions import Fraction


def coefficient(poly, n):
    """n! [r^n] poly(exp(r)), with poly in ascending powers."""
    if n < 0:
        return 0
    return sum(weight * k**n for k, weight in enumerate(poly))


def p(n):
    return coefficient((-1, 3, -3, 1), n)


def comparisons(n):
    u = (0, -1, 1)
    v = (0, 1, 1)
    w = (1, -2, 1)
    n2 = n * (n - 1)
    n3 = n2 * (n - 2)
    a = -4 * p(n) - 12 * n2 * coefficient(u, n - 2) + 8 * n3 * coefficient(v, n - 3)
    b = 2 * coefficient(w, n) - 10 * n * coefficient(u, n - 1) + 4 * n2 * coefficient(v, n - 2)
    c = -4 * coefficient(w, n) + 12 * n * coefficient(u, n - 1) - 4 * n2 * coefficient(v, n - 2)
    yield "A'/z", abs(a), 4 * n2 * p(n - 2), Fraction(1, 4)
    yield "z A'", abs(a), 2 * n * p(n - 1), 1
    yield "B'", abs(b), p(n), 1
    yield "C'/z", abs(c), p(n), 2
    yield "z C'", 2 * (n + 1) * abs(c), p(n + 1), 5


def main():
    start = 32
    ratios = {}
    for n in range(start):
        for name, num, den, bound in comparisons(n):
            row = ratios.setdefault(name, {})
            # Check the inequality even when the denominator vanishes.
            if num > bound * den:
                raise ArithmeticError(f"{name}, n={n}: {num} > {bound} * {den}")
            if den:
                row[n] = Fraction(num, den)

    for name, row in ratios.items():
        peak = max(row.values())
        print(name, peak, "at n =", [n for n in row if row[n] == peak])

    # Base cases and the decreasing ratio in the infinite tail argument.
    if 6 * 2**5 >= 3**5 or 10 * start**3 * 2**start >= 3**start:
        raise ArithmeticError("exponential comparison failed")
    if 2 * (start + 1)**3 >= 3 * start**3:
        raise ArithmeticError("ratio bound failed")


if __name__ == "__main__":
    main()
