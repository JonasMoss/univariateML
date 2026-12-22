"""Exact symmetry tests independent of the native solver and Lean."""
from fractions import Fraction
import math
import unittest

from check_asymmetric_completeness import reflected_product, ties


class ProductSymmetry(unittest.TestCase):
    def test_multiplicities(self):
        self.assertEqual(reflected_product([8., 2., 4., 2., 8.], 0.), 16)
        self.assertIsNone(reflected_product([8., 2., 4., 2., 4.], 0.))
        self.assertIsNone(reflected_product([8., 2., math.nextafter(4., 0.)], 0.))

    def test_subtraction_is_exact(self):
        gap = 2.**-500
        self.assertEqual(1.+gap, 1.)
        self.assertEqual(reflected_product([0., gap], -1.), 1+Fraction(gap))
        for xs in ([], [1., 1.], [0., 1.]):
            with self.assertRaises(ValueError):
                reflected_product(xs, 0.)

    def test_both_midpoint_parities(self):
        rows = list(ties())
        self.assertEqual(len(rows), 12)
        self.assertEqual({odd-even for _, even, odd in rows}, {-1, 1})
        for _, even, odd in rows:
            self.assertEqual((even % 2, odd % 2), (0, 1))
