#!/usr/bin/env python3
"""Interval certificates for TASK-591. Standard library only."""

from decimal import Decimal, localcontext
from fractions import Fraction
from functools import lru_cache
import json
from math import ceil, floor, gcd


SCALE = 1 << 100


@lru_cache(maxsize=32768)
def log_bounds(k):
    """Enclose log(k) on a fixed grid using correctly rounded Decimal.ln."""
    assert 0 < k and k.bit_length() <= 256
    if k == 1:
        return 0, 0
    with localcontext() as ctx:
        ctx.prec = 60
        num, den = Decimal(k).ln().as_integer_ratio()
    # |log(k)| < 256. Decimal's rounding error is below 10**(-56),
    # hence smaller than one grid unit.
    floor = num * SCALE // den
    return floor - 1, floor + 2


def linear_logs(terms, constant=0):
    low = high = SCALE * constant
    for coefficient, k in terms:
        if coefficient == 0:
            continue
        a, b = log_bounds(k)
        if coefficient < 0:
            a, b = b, a
        low += coefficient * a
        high += coefficient * b
    return low, high


def sign(bounds):
    low, high = bounds
    if low > 0:
        return 1
    if high < 0:
        return -1
    raise ArithmeticError(f"Interval did not resolve sign: {bounds}")


def increment(deficits, y, maximum):
    """Enclose total increment at size maximum + y. None gives a shift limit."""
    n = sum(deficits.values())
    total_deficit = sum(d * count for d, count in deficits.items())
    u = y + 1
    right = n * u + total_deficit
    left = right - n
    terms = [(right, right), (-left, left), (-n, n)]
    terms.extend((-count, u + d) for d, count in deficits.items())
    if maximum is None:
        return linear_logs(terms, constant=-n)
    z = maximum + y
    terms.extend([(n * z, z), (-n * z, z + 1)])
    return linear_logs(terms)


def displayed(bounds, places=13):
    """Return decimal endpoints rounded outwards using integer arithmetic."""
    def fixed(k):
        magnitude = abs(k)
        return f"{'-' if k < 0 else ''}{magnitude // 10**places}.{magnitude % 10**places:0{places}d}"

    low, high = bounds
    return [fixed(low * 10**places // SCALE), fixed(-(-high * 10**places // SCALE))]


def first_negative_shift(deficits, y, first):
    """Smallest b >= first with strictly negative difference at y, if any."""
    if sign(increment(deficits, y, None)) > 0:
        return None
    if sign(increment(deficits, y, first)) < 0:
        return first
    left, right = first, 2 * first
    while sign(increment(deficits, y, right)) > 0:
        left, right = right, 2 * right
    while right - left > 1:
        mid = (left + right) // 2
        if sign(increment(deficits, y, mid)) > 0:
            left = mid
        else:
            right = mid
    return right


def two_value_tail(n, k, h, b):
    """Every increment at offset y >= the returned integer is negative."""
    d = Fraction(k * h, n)
    s = b - Fraction(1, 2)
    if s > d * h:
        # The strict logarithmic bound applies at and above this cutoff.
        return max(1, ceil(s * h * (d - Fraction(1, 2)) / (s - d * h)))
    mean = b - d
    g = mean - d * (h - d)
    assert g > 0

    def sum_squares(x):
        return x * (x - 1) * (2 * x - 1) // 6

    p2 = Fraction((n - k) * sum_squares(b) + k * sum_squares(b - h), n)
    return ceil(2 * p2 / g)


def smallest_two_valued():
    """Cover all shifts and all two-valued samples through size 94."""
    checked = dict(proportions=0, endpoint_shifts=0, increments=0,
                   max_first_shift=0, max_tail_offset=0)
    recoveries = []
    for n in range(2, 95):
        for k in range(1, n):
            if gcd(n, k) > 1:
                continue
            for h in range(max(2, n // (2 * k) + 1), (n - 1) // k + 1):
                checked["proportions"] += 1
                deficits = {0: n - k, h: k}
                b = first_negative_shift(deficits, 0, h)
                if b is None:
                    continue
                checked["endpoint_shifts"] += 1
                checked["max_first_shift"] = max(checked["max_first_shift"], b)
                tail = two_value_tail(n, k, h, b)
                checked["max_tail_offset"] = max(checked["max_tail_offset"], tail)
                for y in range(1, tail):
                    checked["increments"] += 1
                    if sign(increment(deficits, y, b)) > 0:
                        recoveries.append([n, k, h, b, y])
    assert recoveries == [[94, 1, 54, 54, 1]], recoveries
    # Every shift above 54 can only recover at y=1, by monotonicity.
    # The first shift where that difference is negative excludes all larger b.
    deficits = {0: 93, 54: 1}
    last = first_negative_shift(deficits, 1, 54) - 1
    smallest = [peak_certificate(deficits, b, [0, 1, 2], [-1, 1, -1], (0, 2))
                for b in range(54, last + 1)]
    return checked, recoveries, smallest


def partitions(total, length, minimum=1):
    """Nondecreasing tuples of positive integers with the given total."""
    if length == 0:
        if total == 0:
            yield ()
        return
    for first in range(minimum, total // length + 1):
        for suffix in partitions(total - first, length - 1, first):
            yield (first,) + suffix


def relative_small_samples(n):
    # Work relative to c = ceil(mean). q counts observations below c,
    # j/n = c - mean, and upper_sum is the sum of positive excesses over c.
    for q in range(1, n):
        for j in range(q + 1, n):
            square = (n - j)**2
            for upper_sum in range((square - 1) // (2 * n) + 1):
                if square >= 2 * n * upper_sum + (j - q)**2:
                    continue
                for r in range(min(upper_sum, n - j - 1) + 1):
                    for upper in partitions(upper_sum, r):
                        for lower in partitions(upper_sum + j, q):
                            yield tuple(-x for x in reversed(lower)) + (0,) * (n - q - r) + upper


def score_tail(deficits, b, mean, g):
    """Tail offset using the rational score bound in TASK-589."""
    n = sum(deficits.values())
    p2 = p3 = 0
    for deficit, count in deficits.items():
        x = b - deficit
        p2 += count * (x * (x - 1) * (2 * x - 1) // 6)
        p3 += count * (x * (x - 1) // 2)**2
    p2 = Fraction(p2, n)
    p3 = Fraction(p3, n)
    correction = max(Fraction(0), p2 - mean**3 / 3)
    left, right = b - 1, b + ceil(2 * p2 / g)
    while right - left > 1:
        mid = (left + right) // 2
        if correction / mid + p3 / (mid * (mid - b + 1)) < g / 2:
            right = mid
        else:
            left = mid
    return right - b


def small_samples(max_n):
    coverage = {}
    for n in range(2, max_n + 1):
        checked = dict(relative_histograms=0, offsets=0, max_tail_offset=0)
        for relative in relative_small_samples(n):
            checked["relative_histograms"] += 1
            counts = {}
            for x in relative:
                d = relative[-1] - x
                counts[d] = counts.get(d, 0) + 1
            d = Fraction(sum(i * k for i, k in counts.items()), n)
            var = sum(k * (i - d)**2 for i, k in counts.items()) / n
            b0 = max(max(counts), floor(d + var) + 1)
            tail = score_tail(counts, b0, b0 - d, b0 - d - var)
            checked["max_tail_offset"] = max(checked["max_tail_offset"], tail)
            earliest = None
            for y in range(tail):
                checked["offsets"] += 1
                if earliest is not None:
                    if sign(increment(counts, y, earliest)) > 0:
                        raise AssertionError((n, relative, earliest, y))
                    if earliest == b0:
                        continue
                first = first_negative_shift(counts, y, b0)
                if first is not None and (earliest is None or first < earliest):
                    earliest = first
        coverage[n] = checked
    return coverage


def peak_certificate(deficits, maximum, offsets, expected_signs, peak_offsets):
    n = sum(deficits.values())
    d = Fraction(sum(i * k for i, k in deficits.items()), n)
    mu = maximum - d
    var = sum(k * (i - d)**2 for i, k in deficits.items()) / n
    assert 0 < var < mu
    evidence = [increment(deficits, y, maximum) for y in offsets]
    assert [sign(value) for value in evidence] == expected_signs
    first, second = peak_offsets
    gap = [0, 0]
    for y in range(first, second):
        low, high = increment(deficits, y, maximum)
        gap[0] += low
        gap[1] += high
    return {
        "histogram": {maximum - i: k for i, k in deficits.items()},
        "n": n,
        "mean": str(mu),
        "variance": str(var),
        "dispersion_gap": str(mu - var),
        "increments": {maximum + y: displayed(value)
                       for y, value in zip(offsets, evidence)},
        "peaks": [maximum + first, maximum + second],
        "second_peak_minus_first": displayed(gap),
        "peak_comparison": sign(gap),
    }


def two_interior():
    maximum = 2000
    deficits = {0: 150, 1: 3766, 2000: 1}
    # The initial +,-,+ and a negative value spend all three zeros.
    right = 4
    while sign(increment(deficits, right, maximum)) > 0:
        right *= 2
    left = 2
    while right - left > 1:
        mid = (left + right) // 2
        if sign(increment(deficits, mid, maximum)) > 0:
            left = mid
        else:
            right = mid
    offsets = sorted({0, 1, 2, left, right})
    return peak_certificate(deficits, maximum, offsets,
                            [1 if i not in (1, right) else -1 for i in offsets],
                            (1, right))


def asymptotic_boundary():
    # 1000 * F_0(d) = (1000 + D) log(1000+D) - D log(D)
    #                 - 1000 log(1000) - 1000, for d = D/1000.
    values = {}
    for numerator, expected in [(542, -1), (543, 1)]:
        terms = [(1000 + numerator, 1000 + numerator),
                 (-numerator, numerator), (-1000, 1000)]
        bounds = linear_logs(terms, -1000)
        assert sign(bounds) == expected
        values[str(Fraction(numerator, 1000))] = displayed(bounds)
    return values


def main():
    coverage, recoveries, smallest = smallest_two_valued()
    three = two_interior()
    print(json.dumps(dict(coverage=coverage, recoveries=recoveries,
                          smallest_two_valued=smallest, two_interior=three,
                          small_samples=small_samples(20),
                          scaled_asymptotic_endpoint_boundary=asymptotic_boundary()), indent=2))


if __name__ == "__main__":
    main()
