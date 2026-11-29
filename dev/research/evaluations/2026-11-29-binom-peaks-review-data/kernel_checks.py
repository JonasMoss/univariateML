#!/usr/bin/env python3
"""Check the K identities by exact integration and high-precision quadrature."""

from fractions import Fraction
import json
from math import ceil

from mpmath import mp


def real(q):
    return mp.mpf(q.numerator) / q.denominator


def affine_pieces(histogram, n, mean):
    knots = sorted({Fraction(k) for k in (0, 1, *histogram, mean, mean + 1)})

    def kernel(x):
        survival = Fraction(sum(k for value, k in histogram.items() if value > x), n)
        return survival + max(0, 1 - x) - min(1, max(0, mean + 1 - x))

    for left, right in zip(knots, knots[1:]):
        third = (right - left) / 3
        first = kernel(left + third)
        second = kernel(right - third)
        yield left, right, 2 * first - second, 2 * second - first


def changes(signs):
    nonzero = [sign for sign in signs if sign]
    return sum(a != b for a, b in zip(nonzero, nonzero[1:]))


def check(histogram):
    n = sum(histogram.values())
    mean = Fraction(sum(x * k for x, k in histogram.items()), n)
    var = sum(k * (x - mean)**2 for x, k in histogram.items()) / n
    gap = mean - var
    maximum = max(histogram)
    assert 0 < var < mean < maximum
    pieces = list(affine_pieces(histogram, n, mean))
    areas = [(b - a) * (ka + kb) / 2 for a, b, ka, kb in pieces]
    moment = sum(a * area + (b - a)**2 * (ka + 2 * kb) / 6
                 for (a, b, ka, kb), area in zip(pieces, areas))
    assert sum(areas) == 0 and moment == -gap / 2
    sign_changes = changes((v > 0) - (v < 0) for a, b, ka, kb in pieces for v in (ka, kb))
    assert sign_changes <= (4 if maximum > mean + 1 else 3 if maximum < mean + 1 else 2)
    c = ceil(mean)
    delta = c - mean
    below = Fraction(sum(k for x, k in histogram.items() if x < c), n)
    through = below + Fraction(histogram.get(c, 0), n)
    if c == 1 or not below < delta < through:
        assert sign_changes <= 2
    else:
        left_height = delta - below
        excess = Fraction(sum(k * (x - c) for x, k in histogram.items() if x > c), n)
        j_at_c = sum(area for (a, _, _, _), area in zip(pieces, areas) if a >= c)
        assert j_at_c == excess - (1 - delta)**2 / 2
        left_piece = next((a, b, ka, kb) for a, b, ka, kb in pieces if b == c)
        a, b, ka, kb = left_piece
        assert b - left_height >= a and kb == left_height and kb - ka == b - a

    m = real(mean)
    g = real(gap)
    with mp.extradps(85):
        layers = [(real(a), real(b), real(ka), real(kb)) for a, b, ka, kb in pieces]

    def scaled_w(t, shift=0):
        if abs(t) < mp.mpf("1e-35"):
            return -g * t / 2
        with mp.extradps(85):
            total = 0
            for a, b, ka, kb in layers:
                slope = (kb - ka) / (b - a)
                total += ((kb - slope / t) * mp.exp((b - shift) * t)
                          - (ka - slope / t) * mp.exp((a - shift) * t)) / t
            return total

    def per_obs(z):
        p = m / z
        return sum(k * (mp.loggamma(z + 1) - mp.loggamma(z + 1 - x) - mp.loggamma(x + 1)
                       + x * mp.log(p) + (z - x) * mp.log1p(-p))
                   for x, k in histogram.items()) / n

    errors = {"F_equals_tW": [], "score": [], "forward_laplace": [], "forward_stieltjes": []}

    def compare(key, a, b):
        error = abs(a - b) / max(1, abs(a), abs(b))
        assert error < mp.mpf("1e-37"), (histogram, key, error)
        errors[key].append(error)

    for t in map(mp.mpf, ("-0.04", "0.001", "0.125")):
        mgf_minus_one = sum(k * mp.expm1(t * x) for x, k in histogram.items()) / n
        raw_f = mgf_minus_one - mp.expm1(t * m) * mp.expm1(t) / t
        compare("F_equals_tW", raw_f, t * scaled_w(t))

    boundary = max(maximum - 1, m)
    for z in ((boundary + maximum) / 2, mp.mpf(maximum), maximum + mp.mpf("2.75")):
        def score_kernel(t):
            return t * scaled_w(t, z + 1) / -mp.expm1(-t)

        delta = per_obs(z + 1) - per_obs(z)
        compare("score", mp.diff(per_obs, z), mp.quad(score_kernel, [0, 1, mp.inf]))
        compare("forward_laplace", delta, mp.quad(lambda t: scaled_w(t, z + 1), [0, 1, mp.inf]))
        transform = sum(mp.quad(lambda x: (ka + (kb - ka) * (x - a) / (b - a)) / (z + 1 - x),
                                [a, b]) for a, b, ka, kb in layers)
        compare("forward_stieltjes", delta, transform)
    return {"histogram": histogram, "mean": str(mean), "variance": str(var),
            "moment": str(moment), "K_sign_changes": sign_changes,
            "max_scaled_errors": {key: mp.nstr(max(values), 4) for key, values in errors.items()}}


if __name__ == "__main__":
    panel = {
        "mean_below_one": {0: 3, 1: 2},
        "maximum_equal_to_mean_plus_one": {0: 1, 1: 2, 2: 1},
        "integer_mean_maximum_above": {1: 1, 4: 7, 5: 1, 6: 1},
        "mean_ceiling_unoccupied": {2: 1, 5: 1},
        "ceiling_test_left_equality": {2: 1, 3: 2},
        "ceiling_test_right_equality": {2: 1, 5: 1, 6: 1},
        "excess_test_first_equality": {0: 1, 5: 6, 6: 1},
        "excess_test_second_equality": {0: 1, 3: 4},
        "minimum_two_valued_witness": {0: 1, 54: 93},
        "two_interior_witness": {0: 1, 1999: 3766, 2000: 150},
    }
    mp.dps = 85
    print(json.dumps({name: check(histogram) for name, histogram in panel.items()}, indent=2))
