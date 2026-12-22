"""Regression tests for randomized held-shape comparisons."""
from fractions import Fraction
import math
from types import SimpleNamespace
import unittest

from check_six import word
import random_data
import random_gaps
from stress_random import compare, COHORTS, EDGE_DIGEST, PINNED
from wire import decode_request, encode_request


class RandomStress(unittest.TestCase):
    def test_reproducible_prefix(self):
        for module in COHORTS:
            rows = list(module.samples())
            self.assertEqual(rows[:7], list(module.samples(count=7)))
            for _, q, _ in rows:
                self.assertEqual(q, decode_request(encode_request(q)))

    def test_pinned_inputs(self):
        from hashlib import sha256
        for (seed, count), digests in PINNED.items():
            for i, (module, digest) in enumerate(zip(COHORTS, digests, strict=True)):
                rows = list(module.samples(seed+i, count))
                self.assertEqual(len(rows), count)
                batch = b"".join(encode_request(q) for _, q, _ in rows)
                self.assertEqual(sha256(batch).hexdigest(), digest)

        edges = b"".join(encode_request(q) for _, q, _ in random_gaps.samples(edges=True))
        self.assertEqual(sha256(edges).hexdigest(), EDGE_DIGEST)

    def test_reflected_midpoint(self):
        _, q, args = list(random_data.samples(6003, 96))[29]
        self.assertEqual(q.family, "fpareto")
        a, b, data, mu = args
        m = Fraction(max(data)) - Fraction(mu)
        hi = float(m)
        lo = math.nextafter(hi, 0.)
        self.assertEqual(2*m, Fraction(lo)+Fraction(hi))
        self.assertLess(2*len(data)*b, a)
        for digits in (100, 180):
            (_, scale), _ = random_data.reference(*args, digits=digits)
            self.assertEqual(scale, word(hi))

    def test_midpoint(self):
        _, q, args = list(random_data.samples())[17]
        self.assertEqual(q.family, "pareto4")
        a, b, data, mu = args
        m = Fraction(min(data)) - Fraction(mu)
        hi = float(m)
        lo = math.nextafter(hi, 0.)
        self.assertEqual(2*m, Fraction(lo)+Fraction(hi))
        self.assertLess(4*a, b)
        self.assertEqual(data.count(min(data)), 2)
        self.assertEqual(max(data)-min(data), 12*math.ulp(lo))
        for digits in (100, 180):
            (_, scale), _ = random_data.reference(*args, digits=digits)
            self.assertEqual(scale, word(lo))

    def test_defer(self):
        cert = SimpleNamespace(status="defer")
        self.assertEqual(compare(cert, "initial-intercept", (1, 2), False), [])
        self.assertEqual(compare(cert, "range 1 2", (1, 2), True), ["accepted-defer"])
        self.assertEqual(compare(cert, "witness 1 3", (1, 2), False), ["candidate-disagreement"])
        with self.assertRaises(ValueError):
            compare(cert, "witness", (1, 2), False)

    def test_proposal(self):
        cert = SimpleNamespace(status="scalezero", first=1, second=None)
        self.assertEqual(compare(cert, "proposal", (1, 0), None), [])
        self.assertEqual(compare(cert, "proposal", (1, 0), False), ["rejected-proposal"])
        self.assertEqual(compare(cert, "proposal", (1, 1), True), ["proposal-disagreement"])
        self.assertEqual(compare(cert, "proposal", None, True), ["unresolved-control"])

    def test_exact_split_scale(self):
        # Direct, unscaled score equations. Enough digits to retain the
        # location signal after cancellation of the saturated terms.
        from mpmath import mp
        _, _, args = list(random_gaps.samples(edges=True))[3]
        a, b, data, mu = args
        with mp.workdps(1000):
            a, b = mp.mpf(a), mp.mpf(b)
            z = sorted(mp.log(mp.mpf(x)-mu) for x in data)

            def scores(c, k):
                t = [k*(x-c) for x in z]
                r = [a-(a+b)/(1+mp.exp(v)) for v in t]
                return sum(r), sum(v*w for v, w in zip(t, r))-len(t)

            mid = (z[4]+z[5])/2
            start = len(z)/sum((x-mid)*(a if x > mid else -b) for x in z)
            c, k = mp.findroot(scores, (mid, start), tol=mp.mpf("1e-850"))
            self.assertLess(max(map(abs, scores(c, k))), mp.mpf("1e-650"))
            pair = word(float(k)), word(float(mp.exp(c)))
        self.assertEqual(pair, (4650808327186235823, 4631749411791062799))
        self.assertEqual(pair, random_gaps.reference(*args)[0])
