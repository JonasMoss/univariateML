"""Standalone checks using algebraically equivalent rate problems."""
import math
import sys
import unittest
from fractions import Fraction as Q

from flint import ctx

from exponential_rates import targets
from held import score_witness
from verifier import OVERFLOW, bits, cell

TINY = math.ulp(0.)
TOP = sys.float_info.max
FAMILIES = {
    "burr": ("shape1", {"scale": 2., "shape2": 1.}),
    "invburr": ("shape1", {"scale": 2., "shape2": 1.}),
    "lomax": ("kappa", {"lambda": .5}),
    "kumar": ("b", {"a": 1.}),
    "gompertz": ("a", {"b": 1.}),
}


class RateTests(unittest.TestCase):
    def sign(self, family, sample, **held):
        free, defaults = FAMILIES[family]
        outcome, values, _ = targets(family, sample, {**defaults, **held})
        self.assertEqual(outcome, "singleton")
        self.assertEqual(set(values), {free})
        return values[free]

    def test_support(self):
        for family, (_, held) in FAMILIES.items():
            for x in ([-1.], [0., .5]):
                if family == "gompertz" and x[0] == 0:
                    continue
                self.assertEqual(targets(family, x, held)[0], "invalid_input")
        self.assertEqual(targets("kumar", [.5, 1.], {"a": 1.})[0], "invalid_input")
        self.assertEqual(targets("gompertz", [-0., 0.], {"b": 1.})[0], "unbounded")

    def test_reciprocal_log_two(self):
        with ctx.workprec(96):
            for family in ("burr", "invburr", "lomax", "kumar"):
                x = .5 if family == "kumar" else 2.
                compare = self.sign(family, [x, x])
                self.assertEqual(compare(Q(7, 5)), 1)
                self.assertEqual(compare(Q(3, 2)), -1)
                self.assertEqual(score_witness(compare, None)["candidate"], bits(math.log2(math.e)))

    def test_power_and_inversion(self):
        # At scale 2 and shape2=2, transform x to (x/2)^2 or its reciprocal.
        with ctx.workprec(96):
            cases = [self.sign("burr", [1., 4., 8.], shape2=2.),
                     self.sign("invburr", [.5, 1., 4.], shape2=2.),
                     self.sign("lomax", [.5, 8., 32.])]
            words = [score_witness(c, None)["candidate"] for c in cases]
            self.assertEqual(len(set(words)), 1)
            a = self.sign("kumar", [.25, .75], a=2.)
            b = self.sign("kumar", [.0625, .5625])
            self.assertEqual(score_witness(a, None), score_witness(b, None))

    def test_gompertz(self):
        with ctx.workprec(96):
            # A zero observation doubles the numerator while leaving the sum alone.
            self.assertEqual(self.sign("gompertz", [1.])(Q(1)), -1)
            self.assertEqual(self.sign("gompertz", [0., 1.])(Q(1)), 1)
            self.assertEqual(self.sign("gompertz", [0., 1.], b=2.)(Q(1)), -1)
            tiny_shape = self.sign("gompertz", [1.], b=TINY)
            self.assertEqual(score_witness(tiny_shape, None)["candidate"], bits(1.))
            tiny_rate = self.sign("gompertz", [TOP], b=TOP)
            self.assertEqual(tiny_rate(cell(0.).upper), -1)
            self.assertEqual(score_witness(tiny_rate, None)["candidate"], bits(0.))

    def test_extreme_transforms(self):
        with ctx.workprec(96):
            for compare in (self.sign("burr", [1.], shape2=TOP),
                            self.sign("invburr", [4.], shape2=TOP),
                            self.sign("kumar", [.5], a=TOP),
                            self.sign("lomax", [TINY], **{"lambda": TINY}),
                            self.sign("gompertz", [TINY], b=TINY)):
                self.assertEqual(compare(OVERFLOW), 1)
            # The gap from the scale survives even when individual logs coincide.
            adjacent = math.nextafter(TOP, 0.)
            compare = self.sign("burr", [TOP], scale=adjacent, shape2=2.**53)
            self.assertEqual(compare(Q(3, 4)), 1)
            self.assertEqual(compare(Q(4, 5)), -1)
            compare = self.sign("kumar", [math.nextafter(1., 0.)], a=TINY)
            self.assertEqual(compare(Q(1, 800)), 1)
            self.assertEqual(compare(Q(1, 750)), -1)


if __name__ == "__main__":
    unittest.main()
