#!/usr/bin/env python3
"""Recheck TASK-591 by directed products of positive rational powers."""

from decimal import Context, ROUND_CEILING, ROUND_FLOOR
from fractions import Fraction
from functools import cache
import json
from math import ceil, comb, factorial, floor, gcd


LOW = Context(prec=45, rounding=ROUND_FLOOR)
HIGH = Context(prec=45, rounding=ROUND_CEILING)
ONE = LOW.create_decimal(1)


def product_bound(terms, ctx):
    """Bound a product of (integer numerator / denominator) ** exponent."""
    value = ONE
    for numerator, denominator, exponent in terms:
        if numerator == denominator or exponent == 0:
            continue
        power = ctx.divide(numerator, denominator)
        while exponent:
            if exponent % 2:
                value = ctx.multiply(value, power)
            exponent //= 2
            if exponent:
                power = ctx.multiply(power, power)
    assert value.is_finite() and value > 0
    return value


# The remainder after term 55 is below 2/56! by a geometric bound.
E_LOW = sum((Fraction(1, factorial(j)) for j in range(56)), Fraction())
E_HIGH = E_LOW + Fraction(2, factorial(56))


def sign_of_product(terms, exp_denominator=0):
    if exp_denominator:
        lower_terms = (*terms, (E_HIGH.denominator, E_HIGH.numerator, exp_denominator))
        upper_terms = (*terms, (E_LOW.denominator, E_LOW.numerator, exp_denominator))
    else:
        lower_terms = upper_terms = terms
    low = product_bound(lower_terms, LOW)
    high = product_bound(upper_terms, HIGH)
    if low > ONE:
        return 1
    if high < ONE:
        return -1
    raise ArithmeticError(f"Unresolved product interval [{low}, {high}] for {terms}")


def offset_comparison(deficits, n, deficit_sum, y, maximum=None):
    """Sign of the likelihood ratio minus one, or its limit over shifts."""
    u = y + 1
    failures = n * y + deficit_sum
    next_failures = failures + n
    terms = [(next_failures, failures, failures), (next_failures, n, n)]
    terms.extend((1, u + deficit, count) for deficit, count in deficits)
    if maximum is None:
        return sign_of_product(terms, exp_denominator=n)
    size = maximum + y
    terms.append((size, size + 1, n * size))
    return sign_of_product(terms)


def first_negative(compare, y, start):
    if compare(y, start) < 0:
        return start
    if compare(y) > 0:
        return None
    low, high = start, start + 1
    while compare(y, high) > 0:
        low, high = high, start + 2 * (high - start)
    while high - low > 1:
        mid = (high + low) // 2
        if compare(y, mid) < 0:
            high = mid
        else:
            low = mid
    return high


def score_cutoff(deficits, n, maximum, d, variance):
    x = [(maximum - deficit, count) for deficit, count in deficits]
    p2 = Fraction(sum(k * a * (a - 1) * (2 * a - 1) // 6 for a, k in x), n)
    p3 = Fraction(sum(k * (a * (a - 1) // 2)**2 for a, k in x), n)
    mean = maximum - d
    gap = mean - variance
    correction = max(Fraction(), p2 - mean**3 / 3)
    low, high = maximum - 1, maximum + ceil(2 * p2 / gap)
    assert gap > 0
    assert correction / high + p3 / (high * (high - maximum + 1)) < gap / 2
    while high - low > 1:
        mid = (low + high) // 2
        upper = correction / mid + p3 / (mid * (mid - maximum + 1))
        if upper < gap / 2:
            high = mid
        else:
            low = mid
    return high - maximum


def two_value_cutoff(deficits, n, b, h, d):
    # B(t) <= 1/[2(t-1)] by -log(1-r/t) <= r/(t-r).
    s = b - 1
    if s > d * h:
        return max(1, ceil(s * h * (d - Fraction(1, 2)) / (s - d * h)))
    return score_cutoff(deficits, n, b, d, d * (h - d))


def likelihood_terms(histogram, size):
    """The full profiled binomial likelihood as a product of rational powers."""
    n = sum(histogram.values())
    successes = sum(x * k for x, k in histogram.items())
    trials = n * size
    failures = trials - successes
    return [(successes, trials, successes), (failures, trials, failures),
            *((comb(size, x), 1, k) for x, k in histogram.items())]


def likelihood_ratio(histogram, size, reference):
    reciprocal = [(den, num, power) for num, den, power
                  in likelihood_terms(histogram, reference)]
    terms = likelihood_terms(histogram, size) + reciprocal
    low = product_bound(terms, LOW)
    high = product_bound(terms, HIGH)
    assert low > ONE or high < ONE
    return [str(low), str(high)]


def exact_likelihood(histogram, size):
    result = Fraction(1)
    for num, den, power in likelihood_terms(histogram, size):
        result *= Fraction(num, den)**power
    return result


def check_two_values():
    candidates = 0
    shifts = 0
    probes = 0
    max_tail = 0
    recoveries = []
    for h in range(2, 94):
        for n in range(h + 1, 95):
            for k in range(n // (2 * h) + 1, (n - 1) // h + 1):
                if gcd(n, k) != 1:
                    continue
                candidates += 1
                deficits = ((0, n - k), (h, k))
                d = Fraction(h * k, n)

                def compare(y, b=None):
                    return offset_comparison(deficits, n, h * k, y, b)

                least = first_negative(compare, 0, h)
                if least is None:
                    continue
                shifts += 1
                cutoff = two_value_cutoff(deficits, n, least, h, d)
                max_tail = max(max_tail, cutoff)
                for y in range(1, cutoff):
                    probes += 1
                    if compare(y, least) > 0:
                        recoveries.append((n, k, h, least, y))

    assert candidates == 5971 and shifts == 2924
    assert recoveries == [(94, 1, 54, 54, 1)], recoveries
    assert offset_comparison(((0, 93), (54, 1)), 94, 54, 1, 56) < 0
    witnesses = []
    for b in (54, 55):
        histogram = {b - 54: 1, b: 93}
        levels = [exact_likelihood(histogram, size) for size in range(b, b + 4)]
        assert levels[3] < levels[2] < levels[0] and levels[1] < levels[2]
        witnesses.append({"histogram": histogram, "strict_peaks": [b, b + 2],
                          "winner": b, "comparisons": "exact rational"})
    return {"triples": candidates, "least_shifts": shifts, "later_probes": probes,
            "largest_tail": max_tail, "recoveries": recoveries, "witnesses": witnesses}


@cache
def partitions(total, least=1):
    if total == 0:
        return ((),)
    return tuple((part, *rest) for part in range(least, total + 1)
                 for rest in partitions(total - part, part))


def relative_histograms(n):
    for lower_sum in range(1, n):
        for upper_sum in range(min(lower_sum, (n + 1) // 2)):
            j = lower_sum - upper_sum
            target = (n - j)**2
            if 2 * n * upper_sum >= target:
                continue
            for lower in partitions(lower_sum):
                q = len(lower)
                if q >= j or target >= 2 * n * upper_sum + (j - q)**2:
                    continue
                for upper in partitions(upper_sum):
                    if len(upper) < n - j:
                        yield (*(-value for value in lower), *((0,) * (n - q - len(upper))),
                               *upper)


def check_short_samples():
    counts = {}
    for n in range(2, 21):
        shape_count = offset_count = 0
        for relative in relative_histograms(n):
            shape_count += 1
            maximum = max(relative)
            histogram = {}
            for value in relative:
                deficit = maximum - value
                histogram[deficit] = histogram.get(deficit, 0) + 1
            deficits = tuple(histogram.items())
            deficit_sum = sum(deficit * k for deficit, k in deficits)
            d = Fraction(deficit_sum, n)
            variance = sum(k * (deficit - d)**2 for deficit, k in deficits) / n
            start = max(max(histogram), floor(d + variance) + 1)
            cutoff = score_cutoff(deficits, n, start, d, variance)

            def compare(y, b=None):
                return offset_comparison(deficits, n, deficit_sum, y, b)

            earliest = None
            for y in range(cutoff):
                offset_count += 1
                if earliest is not None:
                    at_earliest = compare(y, earliest)
                    assert at_earliest < 0, (n, relative, y, earliest)
                    if earliest == start:
                        continue
                first = first_negative(compare, y, start)
                if first is not None and (earliest is None or first < earliest):
                    earliest = first
        counts[n] = {"histograms": shape_count, "offsets": offset_count}
    assert sum(row["histograms"] for row in counts.values()) == 8522
    assert sum(row["offsets"] for row in counts.values()) == 106677, counts
    return counts


def check_replay_tail_boundary():
    histogram = {0: 1, 2: 1, 4: 1, 5: 4, 6: 11}
    p3 = Fraction(1456, 9)
    gap_over_two = Fraction(104, 81)
    assert p3 / (14 * 9) == gap_over_two
    assert 0.0 + p3 / (14 * 9) < gap_over_two
    assert exact_likelihood(histogram, 15) < exact_likelihood(histogram, 14)
    return {"histogram": histogram, "size": 14, "upper_bound": "0",
            "increment_sign": -1, "likelihood_ratio": likelihood_ratio(histogram, 15, 14)}


def check_two_interior():
    histogram = {0: 1, 1999: 3766, 2000: 150}
    ratios = {str(size + 1) + "/" + str(size): likelihood_ratio(histogram, size + 1, size)
              for size in range(2000, 2004)}
    assert [LOW.create_decimal(pair[0]) > ONE for pair in ratios.values()] == [
        True, False, True, False
    ]
    ratios["2003/2001"] = likelihood_ratio(histogram, 2003, 2001)
    assert LOW.create_decimal(ratios["2003/2001"][0]) > ONE
    return {"histogram": histogram, "likelihood_ratios": ratios}


def check_threshold():
    signs = {}
    for d in (542, 543):
        signs[d] = sign_of_product([(1000 + d, 1000, 1000), (1000 + d, d, d)], 1000)
    assert signs == {542: -1, 543: 1}
    return signs


if __name__ == "__main__":
    print(json.dumps({"two_valued_minimum": check_two_values(),
                      "two_interior": check_two_interior(),
                      "endpoint_threshold_signs_per_thousand": check_threshold(),
                      "replay_tail_boundary": check_replay_tail_boundary(),
                      "short_samples": check_short_samples()}, indent=2))
