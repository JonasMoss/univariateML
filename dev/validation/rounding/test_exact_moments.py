"""Check the integer-moment formulas against sums of rational residuals."""
import math
import random
import sys
import unittest
from fractions import Fraction as Q

from exact_moments import targets

TINY = math.ulp(0.)
TOP = sys.float_info.max


class TestExactMoments(unittest.TestCase):
    def test_masks(self):
        for family, held in (("norm", {"mean": 0., "sd": 1.}),
                             ("hnorm", {"mean": 1.}),
                             ("hnorm", {"mu": -1., "sigma": 1.}),
                             ("rayleigh", {"sigma": 1.})):
            with self.assertRaises(ValueError):
                targets(family, [1., 2.], held)

    def test_constant_and_incompatible(self):
        for family, loc, scale in (("norm", "mean", "sd"), ("hnorm", "mu", "sigma")):
            for held in ({}, {loc: 2.}):
                self.assertEqual(targets(family, [2.], held)[:2], ("unbounded", {}))
            self.assertEqual(targets(family, [2.], {scale: TINY})[1],
                             {loc: (Q(2), False)})
            self.assertEqual(targets(family, [2., 2.], {loc: -1.})[1],
                             {scale: (Q(9), True)})
            self.assertEqual(targets(family, [2.], {scale: -0.})[0], "invalid_input")
        self.assertEqual(targets("hnorm", [0., -TINY], {"mu": 0.})[0], "invalid_input")
        self.assertEqual(targets("rayleigh", [2.], {})[1], {"sigma": (Q(2), True)})
        self.assertEqual(targets("rayleigh", [2., -0.], {})[:2], ("multiple", {}))
        self.assertEqual(targets("rayleigh", [0., -TINY], {})[0], "invalid_input")

    def test_extreme_and_random_dyadics(self):
        rng = random.Random(9012)
        samples = [[-TOP, TOP], [0., -TINY], [1., math.nextafter(1., 2.)],
                   [math.nextafter(TOP, 0.), TOP], [TINY, TOP]]
        for _ in range(40):
            samples.append([math.ldexp(rng.uniform(-1., 1.), rng.randint(-1073, 1023))
                            for _ in range(8)])
        for x in samples:
            q = list(map(Q, x))
            for family, loc, scale, c in (("norm", "mean", "sd", sum(q)/len(x)),
                                          ("hnorm", "mu", "sigma", min(q))):
                for held, center in (({}, c), ({loc: -TOP}, Q(-TOP))):
                    expected = sum((v-center)**2 for v in q)/len(x)
                    result = targets(family, x, held)[1]
                    self.assertEqual(result[scale], (expected, True))
                    if not held:
                        self.assertEqual(result[loc], (center, False))
                self.assertEqual(targets(family, x, {scale: TOP})[1], {loc: (c, False)})
            y = [abs(v) or TINY for v in x]
            expected = sum(Q(v)**2 for v in y)/(2*len(y))
            self.assertEqual(targets("rayleigh", y, {})[1], {"sigma": (expected, True)})


if __name__ == "__main__":
    unittest.main()
