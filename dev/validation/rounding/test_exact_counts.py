"""Count-model targets, boundary identification and exact-integer regression."""
import math
import unittest
from fractions import Fraction as Q

from exact_counts import targets


class CountTargets(unittest.TestCase):
    def check_target(self, f, x, expected, **held):
        outcome, values, _ = targets(f, x, held)
        self.assertEqual(outcome, "singleton")
        self.assertEqual(values, {"lambda" if f == "pois" else "prob": (expected, False)})

    def test_integer_totals(self):
        k = 2**53+1
        self.check_target("pois", [k, 2.], Q(k+2, 2))
        self.check_target("geom", [k, 2.], Q(2, k+4))
        self.check_target("binom", [k, 2.], Q(k+2, 2*k), size=k)
        self.check_target("nbinom", [k, 2.], Q(2*k, 3*k+2), size=k)
        self.check_target("pois", [2**1100], Q(2**1100))

    def test_boundaries(self):
        self.check_target("pois", [0], Q(0))
        self.check_target("geom", [0], Q(1))
        self.check_target("binom", [0], Q(0), size=3)
        self.check_target("binom", [3, 3], Q(1), size=3.)
        self.check_target("nbinom", [0], Q(1), size=.25)
        self.check_target("nbinom", [1, 2], Q(1, 7), size=.25)
        self.check_target("nbinom", [2], Q(1, 1+2**1075), size=math.ulp(0.))

    def test_zero_size(self):
        for f, interval in (("binom", "[0,1]"), ("nbinom", "(0,1]")):
            outcome, values, detail = targets(f, [0, 0], {"size": 0})
            self.assertEqual((outcome, values), ("multiple", {}))
            self.assertIn(interval, detail)
            self.assertEqual(targets(f, [0, 1], {"size": 0})[0], "invalid_input")

    def test_support_and_holds(self):
        for f in ("pois", "geom", "binom", "nbinom"):
            h = {"size": 3} if f in ("binom", "nbinom") else {}
            for x in ([], [-1], [1.5], [math.inf], [math.nan]):
                self.assertEqual(targets(f, x, h)[0], "invalid_input")
            with self.assertRaises(ValueError):
                targets(f, [0], dict(h, prob=.5))
        for f in ("binom", "nbinom"):
            with self.assertRaises(ValueError):
                targets(f, [0], {})
            for size in (-1, math.inf, math.nan):
                self.assertEqual(targets(f, [1], {"size": size})[0], "invalid_input")
        self.assertEqual(targets("binom", [1], {"size": 1.5})[0], "invalid_input")
        self.assertEqual(targets("binom", [2**53+1], {"size": float(2**53)})[0],
                         "invalid_input")


if __name__ == "__main__":
    unittest.main()
