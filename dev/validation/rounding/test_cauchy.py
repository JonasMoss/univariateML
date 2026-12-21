"""Exercise joint Cauchy certificates and reject corrupted witnesses."""
from itertools import combinations, product
import json
import math
import sys
import unittest

from cauchy import propose, replay, verify
from verifier import bits, decode


class Cauchy(unittest.TestCase):
    def test_three(self):
        checked = 0
        for levels in combinations((-5, -3, 0, 1, 2, 7, 12), 3):
            for counts in product(range(1, 7), repeat=3):
                if 2*max(counts) >= sum(counts):
                    continue
                x = [a for a, n in zip(levels, counts) for _ in range(n)]
                self.assertEqual(verify(x)["decision"], "certified")
                checked += 1
        self.assertEqual(checked, 3885)

    def test_extremes(self):
        tiny, large = math.ulp(0.), sys.float_info.max
        for x in ([-large, tiny, large], [0, tiny, large], [-tiny, 0, tiny]):
            result = verify(x)
            self.assertEqual(result["decision"], "certified")
            replay(result)
        self.assertEqual(result["location"], bits(0.))
        self.assertEqual(result["scale"], bits(tiny))
        self.assertEqual(verify([-large, -tiny, 0])["location"], bits(-tiny))

    def test_classification(self):
        for x, outcome in (([], "invalid_input"), ([math.inf], "invalid_input"),
                           ([1], "unbounded"), ([-0., 0., 1], "unbounded"),
                           ([1, 2, 1, 3], "unattained"), ([2, 4], "continuum")):
            result = verify(x)
            self.assertEqual(result["outcome"], outcome)
            replay(result)
        self.assertEqual(result["diameter"], [["0x2", "0x1"], ["0x4", "0x1"]])

    def test_exact(self):
        x = [-2, -.5, .5, 2]
        self.assertEqual(verify(x, (0, 1, 0))["location"], bits(0.))
        for w in (None, (0, 1, .5), (0, 1, -.5), (0, 0, 0),
                  (0, 2, 0), (1, 1, 0), (0, 1, 2**-60)):
            self.assertEqual(verify(x, w)["decision"], "inconclusive")

    def test_disk(self):
        for exponent in (-1000, 0, 1000):
            u = 2.**exponent
            x = [-2*u, -u, u, 2*u, 3*u]
            w = propose(x, u, u)
            result = verify(x, w)
            self.assertEqual(result["decision"], "certified")
            self.assertEqual(decode(result["location"]), 1.1535421548249873*u)
            replay(json.loads(json.dumps(result)))
            self.assertEqual(verify(x, (*w[:2], 0))["decision"], "inconclusive")
            with self.assertRaises(ValueError):
                replay(dict(result, scale=bits(0.)))


if __name__ == "__main__":
    unittest.main()
