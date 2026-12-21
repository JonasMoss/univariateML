"""Exercise the relative beta Krawczyk enclosure and escalation cases."""
import math
import random
import sys
import unittest
from collections import Counter

from flint import arb, ctx

from beta_joint import enclose


class JointBeta(unittest.TestCase):
    def solve(self, sample):
        x = sorted(sample)
        for p in (96, 192, 384, 768, 1536, 3072):
            with ctx.workprec(p):
                result = enclose(x)
                if result is None or min(z.rel_accuracy_bits() for z in result) < 60:
                    continue
                a, b = result
                self.assertTrue(a > 0 and b > 0)
                # Directly check that both log-likelihood score ranges cover zero.
                log_x = sum(arb(v).log() for v in x)/len(x)
                log_y = sum((1-arb(v)).log() for v in x)/len(x)
                common = (a+b).digamma()
                self.assertTrue((log_x+common-a.digamma()).contains(0))
                self.assertTrue((log_y+common-b.digamma()).contains(0))
                return a, b, p
        self.fail(f"exhausted precision on {x[:4]}")

    def test_symmetry_and_reflection(self):
        a, b, _ = self.solve([.25, .75])
        self.assertTrue(a.overlaps(b) and a > 1 and a < 2)
        sample = [.125, .25, .375, .625]
        a, b, _ = self.solve(sample)
        c, d, _ = self.solve([1-v for v in sample])
        self.assertTrue(a.overlaps(d) and b.overlaps(c) and a < b)

    def test_adjacent(self):
        above = math.nextafter(.5, 1.)
        with ctx.workprec(96):
            self.assertIsNone(enclose([.5, above]))
        a, b, _ = self.solve([.5, above])
        self.assertTrue(a > b and b > 2**100)
        below = math.nextafter(1., 0.)
        self.solve([math.nextafter(below, 0.), below])

    def test_extreme(self):
        tiny = math.ulp(0.)
        a, b, _ = self.solve([tiny, 2*tiny])
        self.assertTrue(a > 1 and b > sys.float_info.max)
        self.solve([tiny, math.nextafter(1., 0.)])
        self.solve([.5]*999 + [tiny])
        self.solve([2.**-900, math.nextafter(2.**-900, 1.)])

    def test_samples(self):
        rng = random.Random(90)
        counts = Counter()
        for n in (2, 8, 32, 100):
            for _ in range(8):
                _, _, p = self.solve([rng.random() for _ in range(n)])
                counts[p] += 1
        self.assertEqual(counts, {96: 32})

    def test_outside_scope(self):
        for x in ([], [.5], [.5, .5], [0., .5], [.5, 1.]):
            self.assertIsNone(enclose(x))


if __name__ == "__main__":
    unittest.main()
