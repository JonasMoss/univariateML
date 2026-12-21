"""Exercise centered log gaps, exact products and boundary decisions."""
import math
import sys
import unittest
from fractions import Fraction

from flint import arb, ctx

from transformed_normal import targets

TINY = math.ulp(0.)
TOP = sys.float_info.max
MODELS = (("lnorm", "meanlog", "sdlog", 1.), ("logitnorm", "mu", "sigma", .5))


class TestTransformedNormal(unittest.TestCase):
    def test_boundaries(self):
        for family, loc, scale, zero in MODELS:
            self.assertEqual(targets(family, [0., zero], {})[0], "invalid_input")
            for held in ({}, {loc: -0.}):
                self.assertEqual(targets(family, [zero], held)[0], "unbounded")
            self.assertEqual(targets(family, [zero], {scale: 1.})[1], {loc: Fraction(0)})
            with ctx.workprec(96):
                outcome, values, _ = targets(family, [zero], {loc: TINY})
                self.assertEqual(outcome, "singleton")
                self.assertTrue(values[scale].contains(arb(TINY)))
        self.assertEqual(targets("logitnorm", [.5, 1.], {})[0], "invalid_input")

    def test_exact_zero(self):
        for family, loc, x in (("lnorm", "meanlog", [.125, 2., 4.]),
                               ("logitnorm", "mu", [.125, .25, .5, .75, .875])):
            with ctx.workprec(96):
                self.assertIsInstance(targets(family, x, {})[1][loc], Fraction)
                x[-1] = math.nextafter(x[-1], math.inf)
                self.assertGreater(targets(family, x, {})[1][loc], 0)
        # Rounded decimal complements have a nonzero sum of exact logits.
        with ctx.workprec(96):
            self.assertGreater(targets("logitnorm", [.1, .9], {})[1]["mu"], 0)

    def test_adjacent_and_extreme(self):
        for family, loc, scale, zero in MODELS:
            high = TOP if family == "lnorm" else math.nextafter(1., 0.)
            for sample in ([TINY, high], [TINY, 2*TINY], [math.nextafter(high, 0.), high],
                           [zero, math.nextafter(zero, 1.5)]):
                with ctx.workprec(96):
                    _, values, _ = targets(family, sample, {})
                    self.assertGreater(values[scale].rel_accuracy_bits(), 75)
                with ctx.workprec(512):
                    y = [arb(x).log() for x in sample]
                    if family == "logitnorm":
                        y = [z - (1-arb(x)).log() for z, x in zip(y, sample)]
                    self.assertTrue(values[scale].overlaps((y[1]-y[0])/2))
                    self.assertTrue(values[loc].overlaps((y[0]+y[1])/2))

    def test_rounded_held_center(self):
        for family, loc, scale, x in (("lnorm", "meanlog", "sdlog", 2.),
                                      ("logitnorm", "mu", "sigma", .75)):
            held = {loc: math.log(2. if family == "lnorm" else 3.)}
            with ctx.workprec(128):
                outcome, values, _ = targets(family, [x], held)
                self.assertEqual(outcome, "singleton")
                self.assertGreater(values[scale], 0)
                self.assertLess(values[scale], 1e-15)


if __name__ == "__main__":
    unittest.main()
