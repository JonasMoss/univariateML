import math
import sys
import unittest
from fractions import Fraction as Q

import fatigue
from exact import nearest


class FatigueTests(unittest.TestCase):
    def test_two_point(self):
        # At equal counts beta = geometric mean g, alpha² = 2(A/g - 1).
        for k in [1, 2, 4, 32]:
            g = 2**k
            for shift in [-1074, 0, 900]:
                x = math.ldexp(1., shift)
                xs = [x, x*g*g]*2
                answer = nearest(Q((g-1)**2, g), sqrt=True), g*x
                self.assertEqual(fatigue.fit(xs), answer)
                self.assertTrue(fatigue.replay(xs, 0., *answer))

    def test_scale_halfway(self):
        for k in [1, 3]:
            unit = 1 + k*2.**-52
            xs = [0., 8*unit]
            alpha, beta = fatigue.fit(xs, -unit)
            self.assertEqual(beta, 3*unit)
            other = math.nextafter(beta, 0. if k == 1 else math.inf)
            self.assertEqual((Q(beta)+Q(other))/2, 3*Q(unit))
            self.assertTrue(fatigue.replay(xs, -unit, alpha, beta))
            self.assertFalse(fatigue.replay(xs, -unit, alpha, other))

    def test_threshold_and_range(self):
        top = sys.float_info.max
        for xs, mu in [([1., 2., 5.], -2.**60), ([top/2, top], -top),
                       ([0., math.ulp(0.)], -top)]:
            a, b = fatigue.fit(xs, mu)
            self.assertTrue(fatigue.replay(xs, mu, a, b))
            for bad in (math.nextafter(a, math.inf), -a, math.nan):
                self.assertFalse(fatigue.replay(xs, mu, bad, b))
        self.assertEqual(fatigue.fit([top/2, top], -top)[1], math.inf)
        self.assertEqual(a, 0.)
        self.assertEqual(b, top)

    def test_invalid(self):
        for xs in ([], [1., 1.], [0., 1.], [1., math.inf], [math.nan]):
            with self.assertRaises(ValueError):
                fatigue.fit(xs)


if __name__ == "__main__":
    unittest.main()
