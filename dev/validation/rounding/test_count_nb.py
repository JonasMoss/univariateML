"""Independent decimal comparisons and adverse cuts for the free NB pair."""
import math
import unittest
from decimal import Decimal, localcontext
from fractions import Fraction as Q
from unittest.mock import patch

from count_nb import _harmonic, _log_bounds, prob_sign, size_sign
from verifier import OVERFLOW, cell, nearest_cut


def decimal_score(xs, r):
    # Independent small-sample control at the binary64 rounding cuts.
    with localcontext() as ctx:
        ctx.prec = 110
        r = Decimal(r.numerator) / r.denominator
        n = len(xs)
        p = r / (r + Decimal(sum(xs)) / n)
        return sum(1/(r+j) for x in xs for j in range(x)) + n*p.ln()


class CountNB(unittest.TestCase):
    def test_harmonic(self):
        for xs in [(0, 1, 1, 6, 6), (31, 0, 0), (0, 73, 73, 1, 8)]:
            for r in [Q(1, 2**1075), Q(9, 13), Q(2**53+1, 2**52), OVERFLOW]:
                direct = sum(1/(r+j) for x in xs for j in range(x))
                self.assertEqual(Q(*_harmonic(xs, r)), direct)

    def test_reduction_and_log_enclosure(self):
        with localcontext() as ctx:
            ctx.prec = 200
            for x in (Q(1), Q(1)+Q(1, 2**140), Q(3, 2), Q(2), Q(91, 13),
                      Q(2**44-1, 2**38), Q(2**1075+3)):
                for bits in (96, 192, 384):
                    lo, hi = _log_bounds(x, bits)
                    value = (Decimal(x.numerator)/x.denominator).ln() * (1 << bits)
                    self.assertLessEqual(lo, value)
                    self.assertLessEqual(value, hi)

    def test_adjacent_candidates(self):
        for xs in ((0, 3), (0, 1, 1, 4), (0, 0, 5, 5, 19)):
            for compare in (size_sign, prob_sign):
                word = nearest_cut(lambda c: compare(xs, c), positive=True)
                for candidate in (math.nextafter(word, 0.), word, math.nextafter(word, math.inf)):
                    c = cell(candidate)
                    signs = []
                    for cut in (c.lower, c.upper):
                        r = cut
                        if compare is prob_sign:
                            r = Q(sum(xs), len(xs)) * cut/(1-cut)
                        score = decimal_score(xs, r)
                        sign = compare(xs, cut)
                        self.assertEqual(sign, (score > 0) - (score < 0))
                        signs.append(sign)
                    self.assertEqual(c.compare(*signs), candidate == word)

    def test_transforming_rounded_size_loses_a_word(self):
        xs = (0, 4)
        size = Q(nearest_cut(lambda c: size_sign(xs, c), positive=True))
        p = nearest_cut(lambda c: prob_sign(xs, c), positive=True)
        self.assertEqual(float(size/(size+2)), math.nextafter(p, 0.))
        self.assertEqual(p.hex(), "0x1.e94d5399fbcaap-3")

    def test_extremes_and_precision_exhaustion(self):
        xs = (0, 3)
        for compare in (size_sign, prob_sign):
            self.assertEqual(compare(xs, Q(0)), 1)
            self.assertEqual(compare(xs, Q(1, 2**1075)), 1)
            self.assertEqual(compare(xs, OVERFLOW), -1)
        self.assertEqual(prob_sign(xs, Q(1)), -1)
        self.assertEqual(prob_sign(xs, 1-Q(1, 2**1000)), -1)
        with patch("count_nb.PRECISIONS", (96,)):
            with self.assertRaises(ArithmeticError):
                size_sign(xs, OVERFLOW)
            with self.assertRaises(ArithmeticError):
                prob_sign(xs, 1-Q(1, 2**1000))


if __name__ == "__main__":
    unittest.main()
