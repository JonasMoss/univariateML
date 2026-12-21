"""Independent residual and boundary checks for exact reciprocal fits."""

import math
import random
import sys
import unittest
from fractions import Fraction as Q

from exact_reciprocals import targets


TINY = math.ulp(0.)
TOP = sys.float_info.max


class ReciprocalTargets(unittest.TestCase):
    def check_fit(self, family, sample, expected, **held):
        outcome, values, _ = targets(family, sample, held)
        self.assertEqual(outcome, "singleton")
        self.assertEqual(values, {k: (v, False) for k, v in expected.items()})
        for v, _ in values.values():
            self.assertIsInstance(v, Q)

    def test_exponential(self):
        self.check_fit("exp", [0., 2., 3.], {"rate": Q(3, 5)})
        self.check_fit("exp", [TOP, TOP], {"rate": 1 / Q(TOP)})
        self.check_fit("exp", [TINY], {"rate": 2**1074})
        self.assertEqual(targets("exp", [0., -0.], {})[:2], ("unbounded", {}))

    def test_inverse_exponential(self):
        self.check_fit("invexp", [TINY, TINY], {"scale": Q(TINY)})
        self.check_fit("invexp", [2., 3.], {"scale": Q(12, 5)})
        self.check_fit("invexp", [TINY, TOP],
                       {"scale": 2 / (1 / Q(TINY) + 1 / Q(TOP))})

    def test_inverse_gaussian_constant(self):
        for held in ({}, {"mean": 2.}):
            self.assertEqual(targets("invgauss", [2., 2.], held)[:2], ("unbounded", {}))
        self.check_fit("invgauss", [2.], {"mean": Q(2)}, shape=TINY)
        self.check_fit("invgauss", [2.], {"shape": Q(18)}, mean=3.)

    def test_inverse_gaussian_direct_residual(self):
        rng = random.Random(9103)
        for sample in ([1., math.nextafter(1., 2.)], [TINY, TOP],
                       [rng.uniform(.5, 1.) for _ in range(257)]):
            x = list(map(Q, sample))
            mu = sum(x) / len(x)
            for m, held in ((mu, {}), (Q(1), {"mean": 1.})):
                residual = sum((v-m)**2 / (m*m*v) for v in x)
                expected = {"shape": len(x) / residual}
                if not held:
                    expected["mean"] = mu
                self.check_fit("invgauss", sample, expected, **held)
                self.check_fit("invgauss", sample[::-1], expected, **held)

    def test_domain_and_masks(self):
        for family in ("exp", "invexp", "invgauss"):
            for sample in ([], [-TINY, 1.], [math.inf], [math.nan]):
                self.assertEqual(targets(family, sample, {})[0], "invalid_input")
            if family != "exp":
                self.assertEqual(targets(family, [0., 1.], {})[0], "invalid_input")
        for key in ("mean", "shape"):
            for v in (0., -1., math.inf, math.nan):
                self.assertEqual(targets("invgauss", [1.], {key: v})[0], "invalid_input")
        for family, held in (("exp", {"rate": 1.}), ("invexp", {"scale": 1.}),
                             ("invgauss", {"mean": 1., "shape": 1.}),
                             ("invgauss", {"rate": 1.})):
            with self.assertRaises(ValueError):
                targets(family, [1.], held)


if __name__ == "__main__":
    unittest.main()
