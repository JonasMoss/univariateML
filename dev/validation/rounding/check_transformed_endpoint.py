"""Support, degeneracy, held masks and log-distance accuracy for both endpoints."""
import math
import sys
import unittest
from fractions import Fraction as Q

from flint import arb, ctx

from transformed_endpoint import targets

MODELS = (("pareto", "b", "a", min), ("power", "alpha", "beta", max))


class EndpointTests(unittest.TestCase):
    def test_masks(self):
        for f, endpoint, shape, extreme in MODELS:
            with ctx.workprec(96):
                x = [1., 2., 4.]
                b = extreme(x)
                for held in ({}, {endpoint: b}, {shape: 3.}):
                    outcome, values, _ = targets(f, x, held)
                    self.assertEqual(outcome, "singleton")
                    self.assertEqual(set(values), {endpoint, shape} - held.keys())
                    if endpoint in values:
                        self.assertEqual(values[endpoint], Q(b))
                    if shape in values:
                        self.assertTrue(values[shape].overlaps(1 / arb(2).log()))
                # Holding an endpoint strictly beyond the sample changes the solution.
                outside = .5 if f == "pareto" else 8.
                _, values, _ = targets(f, x, {endpoint: outside})
                self.assertTrue(values[shape].overlaps(1 / (2 * arb(2).log())))

    def test_boundary(self):
        for f, endpoint, shape, extreme in MODELS:
            for x in ([1.], [1., 1.]):
                for held in ({}, {endpoint: 1.}):
                    self.assertEqual(targets(f, x, held)[:2], ("unbounded", {}))
                self.assertEqual(targets(f, x, {shape: 1.})[:2],
                                 ("singleton", {endpoint: Q(1)}))
                b = .5 if f == "pareto" else 2.
                self.assertEqual(targets(f, x, {endpoint: b})[0], "singleton")
            for x in ([0.], [-1., 1.]):
                self.assertEqual(targets(f, x, {})[0], "invalid_input")
            self.assertEqual(targets(f, [1., 2.], {endpoint: 1.5})[0], "invalid_input")

    def test_log_distance(self):
        top, tiny = sys.float_info.max, math.ulp(0.)
        for x in ([tiny, top], [math.nextafter(top, 0.), top],
                  [tiny, 2*tiny], [1., math.nextafter(1., 2.)]):
            with ctx.workprec(256):
                ref = 2 / (arb(x[1]).log() - arb(x[0]).log())
            for f, endpoint, shape, extreme in MODELS:
                with ctx.workprec(96):
                    _, values, _ = targets(f, x, {})
                    self.assertEqual(values[endpoint], Q(extreme(x)))
                    self.assertTrue(values[shape].contains(ref))
                    self.assertGreater(values[shape].rel_accuracy_bits(), 85)


if __name__ == "__main__":
    unittest.main()
