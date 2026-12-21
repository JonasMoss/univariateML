"""Direct tests of held-power gamma profile reductions and cut directions."""
import math
import sys
import unittest
from fractions import Fraction as Q

from flint import ctx

from power_gamma import targets
from transformed_gamma import targets as gamma_targets

FAMILIES = ("trgamma", "invtrgamma")
TINY, TOP = math.ulp(0.), sys.float_info.max


class PowerGammaTests(unittest.TestCase):
    def fit(self, family, sample, power, **held):
        outcome, values, _ = targets(family, sample, dict(held, shape2=power))
        self.assertEqual(outcome, "singleton")
        self.assertIsNotNone(values)
        self.assertEqual(set(values), {"shape1", "scale"} - set(held))
        return values

    def bracket(self, compare, lo, hi):
        self.assertEqual(compare(Q(lo)), 1)
        self.assertEqual(compare(Q(hi)), -1)

    def test_power_one(self):
        x = [1., 4.]
        with ctx.workprec(128):
            for f, base in zip(FAMILIES, ("gamma", "invgamma")):
                v = self.fit(f, x, 1.)
                _, ref, _ = gamma_targets(base, x, {})
                for score, original in zip(v.values(), ref.values()):
                    for i in range(1, 21):
                        self.assertEqual(score(Q(i, 4)), original(Q(i, 4)))
                r = self.fit(f, x, 1., shape1=2.)["scale"]
                self.assertEqual(r, Q(5, 4) if f=="trgamma" else Q(16, 5))

    def test_exact_square_root_ties(self):
        # Both scales are 1.5 times the subnormal spacing.
        low = Q(TINY)
        for f, x, shape in [
                ("trgamma", [TINY]*5+[2*TINY]+[3*TINY]*2, 1.5),
                ("invtrgamma", [TINY, 2*TINY], 45/32)]:
            compare = self.fit(f, x, 2., shape1=shape)["scale"]
            self.assertEqual(compare(3*low/2), 0)
            self.bracket(compare, low, 2*low)

    def test_nonintegral(self):
        with ctx.workprec(128):
            for f in FAMILIES:
                # The transformed data are proportional to [1, 4].
                v = self.fit(f, [1., 16.], .5)
                self.bracket(v["shape1"], 2, 3)
                fixed = self.fit(f, [1., 16.], .5, scale=4.)
                self.bracket(fixed["shape1"], 1, 2)
                scale = self.fit(f, [1., 16.], .5, shape1=1.)["scale"]
                if f == "trgamma":
                    self.bracket(scale, 6, 7)
                    self.bracket(v["scale"], Q(1, 2), 2)
                else:
                    self.bracket(scale, 2, 3)
                    self.bracket(v["scale"], 10, 24)

    def test_extreme_powers(self):
        for f in FAMILIES:
            with ctx.workprec(128):
                v = self.fit(f, [1., 2.], TOP)
                self.bracket(v["shape1"], TINY, 1)
                if f == "trgamma":
                    self.bracket(v["scale"], 2., math.nextafter(2., 3.))
                else:
                    self.bracket(v["scale"], math.nextafter(1., 0.), 1.)
                self.assertIsNone(targets(f, [1., 2.], {"shape2": TINY})[1])
            with ctx.workprec(1536):
                v = self.fit(f, [1., 2.], TINY)
                self.assertEqual(v["shape1"](Q(TOP)), 1)
                if f == "trgamma":
                    self.assertEqual(v["scale"](Q(TINY)/2), -1)
                else:
                    self.assertEqual(v["scale"](Q(TOP)), 1)

    def test_support_and_collapse(self):
        for f in FAMILIES:
            for x in ([], [0.], [-1.], [math.inf], [math.nan]):
                self.assertEqual(targets(f, x, {"shape2": 2.})[0], "invalid_input")
            self.assertEqual(targets(f, [2., 2.], {"shape2": 2.})[0], "unbounded")
            self.bracket(self.fit(f, [2.], 2., scale=2.)["shape1"], 1, 2)
            self.bracket(self.fit(f, [2.], 2., shape1=1.)["scale"], 1, 3)


if __name__ == "__main__":
    unittest.main()
