"""Held-location Laplace checks on exact distances and rational rounding cuts."""
import math
import sys
import unittest
from fractions import Fraction as Q

from absolute_distance import targets
from verifier import cell


class AbsoluteDistanceTests(unittest.TestCase):
    def test_continuous_range_and_ties(self):
        top, tiny = sys.float_info.max, math.ulp(0.)
        for sample, mu, expected in (
            ([-top, top], top, Q(top)),
            ([-top], top, 2*Q(top)),
            ([0., tiny], 0., cell(0.).upper),
            ([1.], -2.**-53, cell(1.).upper),
            ([-2., -2.], 1., Q(3)),
        ):
            outcome, values, _ = targets("laplace", sample, {"mu": mu})
            self.assertEqual(outcome, "singleton")
            self.assertEqual(values, {"sigma": expected})

    def test_discrete_exact_root(self):
        # Mean absolute distance 4/3 gives an exact scale 1/2.
        for center in (0, 2**4096, -2**4096):
            x = [center-2, center, center+2]
            outcome, values, _ = targets("dlaplace", x, {"location": center})
            self.assertEqual(outcome, "singleton")
            sign = values["scale"]
            self.assertEqual(sign(Q(1, 2)), 0)
            for cut in (Q(-1), Q(0), cell(.5).lower):
                self.assertEqual(sign(cut), 1)
            for cut in (cell(.5).upper, Q(1), Q(2)):
                self.assertEqual(sign(cut), -1)

    def test_subunit_cut(self):
        # Consecutive distances on opposite sides of the last rounding cut.
        cut = cell(1.).lower
        distance = int(2*cut/(1-cut**2))
        self.assertEqual(float(distance), float(distance+1))
        for d, expected in ((distance, -1), (distance+1, 1)):
            _, values, _ = targets("dlaplace", [-d], {"location": 0})
            self.assertEqual(values["scale"](cut), expected)

    def test_collapse(self):
        for family, key, expected in (("laplace", "mu", "unbounded"),
                                      ("dlaplace", "location", "unattained")):
            self.assertEqual(targets(family, [-1, -1], {key: -1})[:2], (expected, {}))
            self.assertEqual(targets(family, [], {key: 1})[0], "invalid_input")
            with self.assertRaises(ValueError):
                targets(family, [1], {})


if __name__ == "__main__":
    unittest.main()
