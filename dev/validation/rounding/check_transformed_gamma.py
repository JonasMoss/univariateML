"""Run directly with python-flint available to check gamma target reductions."""
import math
import sys
import unittest
from fractions import Fraction as Q

from flint import arb, ctx

from transformed_gamma import targets


class GammaTargets(unittest.TestCase):
    SAMPLES = {
        "gamma": ([1., 4.], "shape", "scale"),
        "invgamma": ([1., 4.], "alpha", "beta"),
        "lgamma": ([2., 16.], "shapelog", "ratelog"),
        "naka": ([1., 2.], "shape", "scale"),
    }

    def fit(self, family, sample, **held):
        outcome, values, _ = targets(family, sample, held)
        self.assertEqual(outcome, "singleton")
        self.assertEqual(set(values), set(self.SAMPLES[family][1:]) - set(held))
        return values

    def bracket(self, compare, low, high):
        self.assertEqual(compare(Q(low)), 1)
        self.assertEqual(compare(Q(high)), -1)

    def test_profile_transfers(self):
        # The four transformed samples are proportional up to permutation,
        # so each profile gap is log(5/4). Its shape root lies in (2, 3).
        with ctx.workprec(128):
            for family, (x, shape, other) in self.SAMPLES.items():
                v = self.fit(family, x)
                self.bracket(v[shape], 2, 3)
                if family == "gamma":
                    self.bracket(v[other], Q(5, 6), Q(5, 4))
                elif family == "invgamma":
                    self.bracket(v[other], Q(16, 5), Q(24, 5))
                elif family == "lgamma":
                    self.bracket(v[other], 1, 2)
                else:
                    self.assertEqual(v[other], Q(5, 2))

    def test_held_shape(self):
        with ctx.workprec(128):
            for family, (x, shape, other) in self.SAMPLES.items():
                v = self.fit(family, x, **{shape: 3.})[other]
                if family == "lgamma":
                    self.assertTrue((v*5*arb(2).log()).contains(6))
                else:
                    expected = {"gamma": Q(5, 6), "invgamma": Q(24, 5), "naka": Q(5, 2)}
                    self.assertEqual(v, expected[family])

    def test_held_scale_or_rate(self):
        with ctx.workprec(128):
            # At transformed observation 1 and rate 1 the equation is psi(a)=0.
            self.bracket(self.fit("gamma", [2.], scale=2.)["shape"], 1, 2)
            self.bracket(self.fit("invgamma", [2.], beta=2.)["alpha"], 1, 2)
            self.bracket(self.fit("lgamma", [2.], ratelog=2.)["shapelog"], 1, 2)
            self.bracket(self.fit("naka", [2.], scale=2.)["shape"], 1, 2)
            self.assertEqual(targets("naka", [2.], {"scale": 4.})[0], "unbounded")

    def test_domains(self):
        for family in self.SAMPLES:
            for sample in ([], [0.], [math.nan], [math.inf]):
                self.assertEqual(targets(family, sample, {})[0], "invalid_input")
            self.assertEqual(targets(family, [2., 2.], {})[0], "unbounded")
        self.assertEqual(targets("lgamma", [1., 2.], {})[0], "invalid_input")

    def test_extreme_shapes(self):
        with ctx.workprec(384):
            for family, (_, shape, _) in self.SAMPLES.items():
                x = [2., math.nextafter(2., math.inf)]
                self.bracket(self.fit(family, x)[shape], 2**90, 2**120)
            tiny, top = math.ulp(0.), sys.float_info.max
            self.bracket(self.fit("gamma", [tiny, top])["shape"], Q(1, 1024), 1)
            self.assertEqual(self.fit("naka", [top], shape=2.)["scale"], Q(top)**2)
            self.assertEqual(self.fit("naka", [tiny], shape=2.)["scale"], Q(tiny)**2)


if __name__ == "__main__":
    unittest.main()
