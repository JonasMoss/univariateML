"""Standalone zeta score checks for exact counts and precision retries."""
import unittest
from fractions import Fraction as Q

from flint import ctx

from score_zeta import comparator
from verifier import OVERFLOW, cell


class TestZetaScore(unittest.TestCase):
    def test_domain_and_upper_guard(self):
        with ctx.workprec(96):
            for n in (1, 2, 7, 16, 1024):
                sign = comparator([1]*(n-1) + [2])
                self.assertEqual(sign(-OVERFLOW), 1)
                self.assertEqual(sign(Q(1)), 1)
                self.assertEqual(sign(cell(1.).upper), 1)
                self.assertEqual(sign(Q(n.bit_length()+3)), -1)
                self.assertEqual(sign(OVERFLOW), -1)

    def test_slope_and_multiplicities(self):
        with ctx.workprec(96):
            for sample in ([2], [2]*8, [1, 4], [1, 1, 8]):
                sign = comparator(sample)
                self.assertEqual(sign(Q(3, 2)), 1)
                self.assertEqual(sign(Q(2)), -1)
            self.assertEqual(comparator([1, 2])(Q(2)), 1)

    def test_adjacent_integer_counts_and_retry(self):
        # exp(-zeta'(65/64)/zeta(65/64)) lies strictly between these counts.
        x = 3511013249383573185062476556
        self.assertEqual(float(x), float(x+1))
        for count, expected in ((x, 1), (x+1, -1)):
            sign = comparator([count])
            with ctx.workprec(64):
                self.assertIsNone(sign(Q(65, 64)))
            with ctx.workprec(192):
                self.assertEqual(sign(Q(65, 64)), expected)

    def test_count_beyond_binary64(self):
        with ctx.workprec(96):
            sign = comparator([2**50000 + 1])
            self.assertEqual(sign(Q(1) + Q(1, 65536)), 1)
            self.assertEqual(sign(Q(1) + Q(1, 16384)), -1)


if __name__ == "__main__":
    unittest.main()
