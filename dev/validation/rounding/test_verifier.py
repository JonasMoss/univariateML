import json
import math
import random
import sys
import unittest
from fractions import Fraction as Q
from pathlib import Path

from verifier import OVERFLOW, bits, cell, check_exact, decode, normal, replay

TINY = math.ulp(0.)
MAX = sys.float_info.max
MIN = sys.float_info.min
FIXTURES = Path(__file__).with_name("normal.jsonl")


class TestVerifier(unittest.TestCase):
    def test_shared_cuts(self):
        for x in (-MAX, -2., -1., -MIN, -TINY, 0., TINY,
                  math.nextafter(MIN, 0.), MIN, 1., math.nextafter(1., 2.), 2.):
            y = math.nextafter(x, math.inf)
            a, b = cell(x), cell(y)
            self.assertEqual(a.upper, b.lower)
            self.assertNotEqual(a.owns_upper, b.owns_lower)
            self.assertEqual(bits(float(a.upper)), bits(x if a.owns_upper else y))
            self.assertEqual(a.decide(Q(x), Q(y)), "inconclusive")
            self.assertEqual(a.decide(Q(y), Q(y)), "excluded")
            self.assertEqual(a.decide(Q(x), Q(x)), "certified")
        self.assertEqual(1 - cell(1.).lower, Q(1, 2**54))
        self.assertEqual(cell(1.).upper - 1, Q(1, 2**53))

    def test_zero_and_overflow(self):
        self.assertEqual(cell(-0.).decide(Q(0), Q(0)), "excluded")
        self.assertEqual(cell(0.).decide(Q(0), Q(0)), "certified")
        half = Q(TINY)/2
        self.assertEqual(cell(-0.).decide(-half, -half), "certified")
        self.assertEqual(cell(0.).decide(-half, half), "inconclusive")
        for sign in (1, -1):
            self.assertEqual(check_exact(sign*MAX, sign*OVERFLOW)["decision"], "out_of_range")
            self.assertEqual(check_exact(sign*MAX, sign*(OVERFLOW-1))["decision"], "certified")
        self.assertEqual(check_exact(MAX, OVERFLOW**2, sqrt=True)["decision"], "out_of_range")
        for bad in (math.nan, math.inf, -math.inf):
            with self.assertRaises(ValueError):
                cell(bad)

    def test_exact_square_root(self):
        for x in (0., TINY, MIN, 1., math.nextafter(1., 2.), 2.):
            boundary = cell(x).upper
            y = math.nextafter(x, math.inf)
            for target in (boundary, (Q(x)+boundary)/2, (boundary+Q(y))/2):
                for z in (x, y):
                    self.assertEqual(check_exact(z, target**2, sqrt=True)["decision"],
                                     cell(z).decide(target, target))

    def test_random_rationals(self):
        rng = random.Random(91)
        for _ in range(1000):
            v = Q(rng.randrange(-2**64, 2**64), rng.randrange(1, 2**64))
            v *= Q(2)**rng.randrange(-1076, 950)
            z = float(v)
            self.assertEqual(check_exact(z, v)["decision"], "certified")
            for direction in (-math.inf, math.inf):
                self.assertEqual(check_exact(math.nextafter(z, direction), v)["decision"],
                                 "excluded")

    def test_records(self):
        for line in FIXTURES.read_text().splitlines():
            row = json.loads(line)
            replay(row)
            if row["outcome"] != "singleton":
                continue
            sample = list(map(decode, row["inputs"]))
            pair = [decode(row[k]["candidate"]) for k in ("mean", "sd")]
            for j, k in enumerate(("mean", "sd")):
                self.assertEqual(row[k]["decision"], "certified")
                for direction in (-math.inf, math.inf):
                    wrong = pair.copy()
                    wrong[j] = math.nextafter(pair[j], direction)
                    if math.isfinite(wrong[j]):
                        self.assertEqual(normal(sample, *wrong)[k]["decision"], "excluded")
            row["mean"]["signs"][0] += 1
            with self.assertRaises(ValueError):
                replay(row)

    def test_outcomes(self):
        for x in ([], [1., math.nan], [math.inf]):
            self.assertEqual(normal(x, 0., 0.)["outcome"], "invalid_input")
        self.assertEqual(normal([-0., 0.], 0., 0.)["outcome"], "unbounded")
        self.assertEqual(normal([0., -TINY], -0., 0.)["mean"]["decision"], "certified")


if __name__ == "__main__":
    unittest.main()
