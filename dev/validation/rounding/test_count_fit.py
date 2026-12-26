"""Adversarial checks on the joint count-model search and public words."""
from fractions import Fraction
import math
from random import Random
import unittest
from unittest.mock import patch

from count_fit import HIGH, LOW, _round, fit, verify
from verifier import cell


FAMILIES = ("pig", "nbinom")


class CountFit(unittest.TestCase):
    def test_invalid_requests(self):
        for family, xs in (("other", (0, 4)), ("pig", ()), ("nbinom", (0, 4.)),
                           ("pig", (0, -2)), ("nbinom", (True, 5))):
            with self.assertRaises(ValueError):
                fit(family, xs)
            with self.assertRaises(ValueError):
                verify(family, xs, (1., .5))

    def test_regime_before_candidate_or_degree(self):
        for family in FAMILIES:
            for xs, expected in (((0, 0), "zero"), ((0, 2), "poisson"),
                                 ((10**90,)*2, "poisson"), ((0, 257), "inconclusive"),
                                 (tuple(range(46)), "inconclusive")):
                self.assertEqual(fit(family, xs), (expected, None))
                self.assertEqual(verify(family, xs, (1., .5)), expected)

    def test_invalid_and_outside_budget(self):
        xs = (0, 4)
        for family in FAMILIES:
            _, pair = fit(family, xs)
            for bad in (None, pair[:1], list(pair), (*pair, .5)):
                self.assertEqual(verify(family, xs, bad), "excluded")
            for i in (0, 1):
                for z in (0., -0., -1., math.inf, -math.inf, math.nan, 1, True, "1"):
                    bad = pair[:i] + (z,) + pair[i+1:]
                    self.assertEqual(verify(family, xs, bad), "excluded")
                tiny = pair[:i] + (math.ulp(0.),) + pair[i+1:]
                self.assertEqual(verify(family, xs, tiny), "inconclusive")
            self.assertEqual(verify(family, xs, (2*HIGH, pair[1])), "inconclusive")
        for p in (1., math.nextafter(1., math.inf)):
            self.assertEqual(verify("nbinom", xs, (float.fromhex("0x1.417381166cb30p-1"), p)),
                             "excluded")

    def test_log_budget(self):
        xs = (0, 4)
        _, pair = fit("nbinom", xs)
        with patch("count_nb.PRECISIONS", (8,)):
            self.assertEqual(fit("nbinom", xs), ("inconclusive", None))
            self.assertEqual(verify("nbinom", xs, pair), "inconclusive")

    def test_midpoint_search(self):
        # Both cuts of an even word round to it, including at the budget edges.
        for z in (LOW, 1., 1.5, HIGH):
            for target in (cell(z).lower, cell(z).upper):
                self.assertEqual(_round(lambda q: (target > q) - (target < q)), z)
        for target in (Fraction(LOW)/2, Fraction(HIGH)*2):
            with self.assertRaises(ArithmeticError):
                _round(lambda q: (target > q) - (target < q))

    def test_seed_order_does_not_change_cell(self):
        for z in (LOW, 1., 1.5, HIGH):
            for target in (cell(z).lower, cell(z).upper):
                for seed in (LOW, HIGH, z, math.nextafter(z, 0.), math.nextafter(z, math.inf)):
                    self.assertEqual(_round(lambda q: (target > q) - (target < q), seed), z)
        for family in FAMILIES:
            xs = (0, 4)
            expected = fit(family, xs)
            for seed in ((LOW, HIGH), (HIGH, LOW), (math.nan, math.inf), (1.,), expected[1]):
                self.assertEqual(fit(family, xs, seed), expected)

    def test_pig_rational_roots(self):
        for xs, target in (((0,)*13 + (2,)*3, (3/8, 3/32)),
                           ((0,)*13 + (3,)*7, (21/20, 21/50))):
            self.assertEqual(fit("pig", xs), ("certified", target))
            self.assertEqual(verify("pig", xs, target), "certified")

    def test_probability_from_rounded_size_is_excluded(self):
        xs = (0, 4)
        size = float.fromhex("0x1.417381166cb30p-1")
        p = float.fromhex("0x1.e94d5399fbcaap-3")
        self.assertEqual(fit("nbinom", xs), ("certified", (size, p)))
        wrong = float(Fraction(size)/(Fraction(size) + 2))
        self.assertEqual(wrong, math.nextafter(p, 0.))
        self.assertEqual(verify("nbinom", xs, (size, wrong)), "excluded")

    def test_replication_permutation_and_neighbours(self):
        rng = Random(96)
        for _ in range(12):
            # A block of zeros equal in length to the positive block gives
            # variance at least mean², with mean strictly above one.
            n = rng.randrange(1, 12)
            xs = (0,)*n + tuple(rng.randrange(3, 18) for _ in range(n))
            copies = list(xs)*rng.randrange(2, 6)
            rng.shuffle(copies)
            for family in FAMILIES:
                status, pair = fit(family, xs)
                self.assertEqual(status, "certified")
                self.assertEqual(fit(family, tuple(copies)), (status, pair))
                self.assertEqual(verify(family, xs[::-1], pair), "certified")
                for i in (0, 1):
                    for direction in (0., math.inf):
                        z = math.nextafter(pair[i], direction)
                        bad = pair[:i] + (z,) + pair[i+1:]
                        self.assertEqual(verify(family, xs, bad), "excluded", (family, xs, bad))


if __name__ == "__main__":
    unittest.main()
