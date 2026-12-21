"""Independent checks for signs of logarithmic-series coefficient cuts."""
import unittest
from decimal import Decimal, localcontext
from fractions import Fraction as Q

from flint import ctx

from score_lgser import comparator


class LogSeriesChecks(unittest.TestCase):
    def test_support_and_orientation(self):
        # The mean at theta=1/2 is 1/log(2), between 4/3 and 3/2.
        with ctx.workprec(96):
            compare = comparator([1, 2])
            for cut in (Q(-1), Q(0), Q(1, 2**1075), Q(1, 2)):
                self.assertEqual(compare(cut), 1)
            for cut in (Q(2, 3), 1-Q(1, 2**1075), Q(1), Q(2)):
                self.assertEqual(compare(cut), -1)
            self.assertEqual(comparator([1, 1, 2])(Q(1, 2)), -1)

    def test_unit_difference_above_binary64(self):
        # Two counts that round to the same double straddle the model mean.
        k = 128
        cut = 1-Q(1, 2**k)
        with localcontext() as dc:
            dc.prec = 100
            mean = Decimal(2**k-1)/(k*Decimal(2).ln())
            below = int(mean)
            self.assertTrue(below < mean < below+1)
        self.assertEqual(float(below), float(below+1))
        low, high = comparator([below]), comparator([below+1])
        with ctx.workprec(64):
            self.assertIsNone(low(cut))
            self.assertIsNone(high(cut))
        with ctx.workprec(192):
            self.assertEqual(low(cut), -1)
            self.assertEqual(high(cut), 1)

    def test_extreme_upper_cut(self):
        # theta_hat can round to 1 even though the real fit is strictly below 1.
        with ctx.workprec(96):
            compare = comparator([2**4096])
            self.assertEqual(compare(1-Q(1, 2**54)), 1)
            self.assertEqual(compare(1-Q(1, 2**1075)), 1)
            self.assertEqual(compare(Q(1)), -1)


if __name__ == "__main__":
    unittest.main()
