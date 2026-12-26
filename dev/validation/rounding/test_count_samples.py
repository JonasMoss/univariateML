"""Check paired count samples against direct rational central moments."""
from fractions import Fraction
from itertools import combinations_with_replacement
import unittest

from count_samples import classify, samples


def dispersion(xs):
    mean = Fraction(sum(xs), len(xs))
    return sum((x - mean)**2 for x in xs)/len(xs) - mean


class CountSamples(unittest.TestCase):
    def test_support(self):
        for xs in (None, (), (1, -1), (0, False), (1., 0), (0, Fraction(2)),
                   (float("inf"),), (float("nan"),)):
            with self.assertRaises(ValueError):
                classify(xs)

    def test_small_samples(self):
        for n in range(1, 7):
            for xs in combinations_with_replacement(range(6), n):
                expected = "zero" if not any(xs) else "finite" if dispersion(xs) > 0 else "poisson"
                self.assertEqual(classify(xs), expected, xs)
        # Divisor n-1 would choose a finite fit for this equidispersed sample.
        self.assertEqual(classify((0, 2)), "poisson")

    def test_integer_precision(self):
        for k in (2**32, 2**600):
            # Mean k², variance k², then move the pair together one count.
            for shift, expected in ((-1, "finite"), (0, "poisson"), (1, "poisson")):
                xs = (k*k - k + shift, k*k + k + shift)
                self.assertEqual(classify(xs), expected)

    def test_fixtures(self):
        rows = list(samples())
        cases = dict(rows)
        self.assertEqual(len(rows), len(cases))
        self.assertEqual(rows, list(samples()))
        for name, xs in rows:
            self.assertEqual(classify(xs), classify(xs[::-1]), name)
        for name, gap in (("near_below", -1), ("equal", 0), ("near_above", 1)):
            xs = cases[name]
            self.assertEqual(dispersion(xs)*len(xs)**2, gap)
            self.assertEqual(classify(xs), "finite" if gap > 0 else "poisson")
        for n in (128, 4096):
            self.assertEqual(cases[f"repeat_{n}"], cases["max_4"]*(n//4))
        for k in (4, 8, 16, 32, 64, 128, 256, 257):
            self.assertEqual(cases[f"max_{k}"], (0, 1, 2, k))
            self.assertEqual(classify(cases[f"max_{k}"]), "finite")


if __name__ == "__main__":
    unittest.main()
