"""Exact score substitutions, tie challenges and replay for fixed-cutoff Huber."""
from collections import Counter
from fractions import Fraction as Q
from itertools import combinations_with_replacement
import json
import math
import sys
import unittest

from huber import Scale, replay, verify
from verifier import bits, decode

TINY = math.ulp(0.)
TOP = sys.float_info.max


def words(record):
    return {k: c["candidate"] for k, c in record["coefficients"].items()}


class HuberTest(unittest.TestCase):
    def check_scores(self, r):
        # Evaluate directly, clipping each residual independently of the proposed split.
        root = Scale(*map(Q, r["scale_equation"]))
        e = Q(decode(r["held"]["epsilon"]))
        for k, c in r["coefficients"].items():
            if k == "sigma":
                continue
            a, b = map(Q, c["affine"])
            u = v = w = y = Q(0)
            for word in r["inputs"]:
                p, q = Q(decode(word))-a, -b
                # residual = p + q*s, clipped residual = h + j*s
                if root.compare(p, q-e) >= 0:
                    h, j = 0, e
                elif root.compare(p, q+e) <= 0:
                    h, j = 0, -e
                else:
                    h, j = p, q
                u += h
                v += j
                w += p*h + (q*j-1)*root.constant
                y += p*j + q*h + (q*j-1)*root.linear
            self.assertEqual(root.compare(u, v), 0)
            self.assertEqual(root.compare(w, y), 0)

    def checked(self, data, epsilon):
        r = verify(data, epsilon)
        replay(json.loads(json.dumps(r)))
        self.assertEqual(r["decision"], "certified")
        self.check_scores(r)
        return r

    def test_grid(self):
        counts = Counter()
        for n in range(2, 7):
            for x in combinations_with_replacement(range(-2, 3), n):
                if x[0] == x[-1]:
                    continue
                for e in (.5, 1., 1.345, 2.):
                    r = self.checked(x, e)
                    counts[r["outcome"]] += 1
                    if r["core"] == [n//2, n//2]:
                        counts["all_tail"] += 1
        self.assertEqual(counts, dict(singleton=1595, interval=129, all_tail=159))

    def test_interval(self):
        r = self.checked([4, 0], .5)
        self.assertEqual(words(r), dict(lower=bits(.5), upper=bits(3.5), sigma=bits(1)))
        # A genuine interval narrower than a rounding cell.
        r = self.checked([0, 1, 1 + 2**-51, 1 + 2**-51], 1.75*2**-26)
        self.assertEqual(r["outcome"], "interval")
        self.assertEqual(words(r)["lower"], words(r)["upper"])

    def test_ties(self):
        for a in (1., 1.+2**-52):
            b = math.nextafter(a, 2.)
            for e in (1., 2.):
                r = self.checked([a, b], e)
                self.assertEqual(words(r)["mu"], bits(a if a == 1. else b))
        r = self.checked([-TINY, 0], 1.)
        self.assertFalse(r["candidate_in_domain"])
        self.assertEqual(words(r), dict(mu=bits(-0.), sigma=bits(0.)))
        r = self.checked([-TOP, TOP], TOP)
        self.assertEqual(words(r), dict(mu=bits(0.), sigma=bits(TOP)))
        self.checked([-TOP, TINY, TOP], TINY)

    def test_challenges(self):
        x = [10, 2, 3, 1]
        r = self.checked(x, 1.345)
        self.assertEqual(r["core"], [0, 3])
        for k in words(r):
            for direction in (-math.inf, math.inf):
                c = {k: decode(w) for k, w in words(r).items()}
                c[k] = math.nextafter(c[k], direction)
                wrong = verify(x, 1.345, candidate=c)
                self.assertEqual(wrong["decision"], "excluded")
                replay(wrong)
        with self.assertRaises(ValueError):
            replay(dict(r, core=[0, 4]))
        r["coefficients"]["mu"]["signs"][0] = 0
        with self.assertRaises(ValueError):
            replay(r)

    def test_diagnostics(self):
        for x, e in [([], 1), ([math.inf], 1), ([0], math.nan), ([0], 0)]:
            self.assertEqual(verify(x, e)["outcome"], "invalid_input")
        self.assertEqual(verify([1, 1], .1)["outcome"], "unbounded")


if __name__ == "__main__":
    unittest.main()
