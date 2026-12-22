"""Check the grid arithmetic on synthetic, syntactically valid U1 records."""
import unittest
from dataclasses import replace

if __package__:
    from .campaign_precision import coarsen
    from .wire import Box, Certificate, Probe, Request, encode_certificate
else:
    from campaign_precision import coarsen
    from wire import Box, Certificate, Probe, Request, encode_certificate


class Precision(unittest.TestCase):
    def test_probes(self):
        p = Probe(17, (Box(2, 99),), Box(-102, -99), Box(100, 201))
        c = Certificate(Request("weibull", (1,)), "ok", 2, 3, 1, (Box(-4, 2),), p, p)
        q = Probe(17, (Box(0, 100),), Box(-200, 0), Box(100, 300))
        result = coarsen(c, 24)
        self.assertEqual(result, replace(c, z=(Box(-100, 100),), a=q, b=q))
        self.assertEqual(coarsen(result, 24), result)
        self.assertEqual(coarsen(c, 26), c)
        encode_certificate(result)

    def test_fine_and_wide(self):
        z = Box(-3, 7)
        p = Probe(17, (z,), z, z)
        c = Certificate(Request("weibull", (1,)), "ok", 2, 3, 1, (z,), p, p, mode="fine")
        for mode, places in (("fine", 42), ("finewide", 42), ("wide", 26)):
            trial = replace(c, mode=mode)
            q = coarsen(trial, places - 1)
            self.assertEqual(q.a.weights, (Box(-10, 10),))
            self.assertEqual(coarsen(trial, places), trial)
            encode_certificate(q)

    def test_rectangle(self):
        z = Box(-1, 2)
        c = Certificate(Request("loglogistic", (1,)), "ok", 2, 3, 1, (z,),
                        lower=z, upper=z, pair=1, c=Box(7, 7), k=Box(1, 2), faces=(z,) * 4)
        w = Box(-10**6, 10**6)
        result = coarsen(c, 20)
        self.assertEqual(result, replace(c, z=(w,), lower=w, upper=w,
                                         k=Box(0, 10**40), faces=(w,) * 4))
        self.assertEqual(coarsen(c, 60), c)
        self.assertEqual(coarsen(replace(c, c=z), 30).c, Box(-10**30, 10**30))
        encode_certificate(result)

    def test_held(self):
        z = Box(-93, -22)
        c = Certificate(Request("frechet_scale", (1,), 2, 3), "ok", 4, flag=1,
                        mode="cuts", z=(z,), lower=z, upper=z, e_lower=(z,), e_upper=(z,))
        w = Box(-100, -20)
        result = coarsen(c, 25)
        self.assertEqual(result, replace(c, z=(w,), lower=w, upper=w,
                                         e_lower=(w,), e_upper=(w,)))
        encode_certificate(result)

    def test_box_free_and_invalid_digits(self):
        c = Certificate(Request("logistic_location", (1,), 2), "ok", 0, flag=1, mode="reflect")
        self.assertEqual(coarsen(c, 0), c)
        for digits in (-1, 61, 24.0, True):
            with self.assertRaises(ValueError):
                coarsen(c, digits)


if __name__ == "__main__":
    unittest.main()
