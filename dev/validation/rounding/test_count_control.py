"""Regression checks on the high-precision count-model controls."""
from fractions import Fraction
import unittest

from mpmath import mp

from count_control import reference
from count_samples import samples


class CountControlTest(unittest.TestCase):
    def test_rational_pig(self):
        # w = 3/7, z = 1 at this fit. Then E_3 = (3 + 6)/(1 + 3 + 3)
        # and seven threes give 9 = sum(x) w.
        fit = reference("pig", (0,)*13 + (3,)*7)
        self.assertEqual(fit, (float(Fraction(21, 20)), float(Fraction(21, 50))))

    def test_probability_uses_unrounded_size(self):
        size, prob = reference("nbinom", (0, 4))
        self.assertEqual(size.hex(), "0x1.417381166cb30p-1")
        self.assertEqual(prob.hex(), "0x1.e94d5399fbcaap-3")
        rounded = Fraction(size)
        self.assertNotEqual(prob, float(rounded/(rounded+2)))

    def test_near_poisson(self):
        xs = dict(samples())["near_above"]
        before = mp.prec
        for family, words in (
            ("pig", ("0x1.f8007ff800800p-1", "0x1.e89dff9dc6477p+23")),
            ("nbinom", ("0x1.5540a9f5b30c6p+22", "0x1.fffffa17a2fccp-1")),
        ):
            self.assertEqual(tuple(x.hex() for x in reference(family, xs)), words)
            self.assertEqual(before, mp.prec)

    def test_preconditions(self):
        for xs in ((), (0,), (2, 2), (0, 2), (-1, 2), (0., 3), (False, 3)):
            with self.assertRaises(ValueError):
                reference("pig", xs)
        with self.assertRaises(ValueError):
            reference("other", (0, 3))


if __name__ == "__main__":
    unittest.main()
