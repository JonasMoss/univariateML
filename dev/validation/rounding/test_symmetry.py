import math
import sys
import unittest
from fractions import Fraction as Q

from verifier import check_exact, logistic_center


class TestSymmetry(unittest.TestCase):
    def test_both_midpoint_parities(self):
        x = 1.
        y = math.nextafter(x, 2.)
        z = math.nextafter(y, 2.)
        for pair, even in (([x, y], x), ([y, z], z)):
            center = logistic_center(pair)
            self.assertEqual(center, (Q(pair[0]) + Q(pair[1])) / 2)
            self.assertEqual(check_exact(even, center)["decision"], "certified")
            self.assertEqual(check_exact(y, center)["decision"], "excluded")

    def test_symmetry_is_exact(self):
        self.assertEqual(logistic_center([3., -3., 0., -0.]), 0)
        self.assertIsNone(logistic_center([3., -3., math.ulp(0.)]))
        self.assertIsNone(logistic_center([-1., -1., 1.]))
        self.assertIsNone(logistic_center([0., 1., 2., math.nextafter(3., 4.)]))
        top = sys.float_info.max
        self.assertGreater(logistic_center([top, top/2]), Q(top/2))
        self.assertEqual(logistic_center([-math.ulp(0.), 0.]), -Q(1, 2**1075))
        for bad in ([], [1., 1.], [1., math.inf]):
            with self.assertRaises(ValueError):
                logistic_center(bad)
