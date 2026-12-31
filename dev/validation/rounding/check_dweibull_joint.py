"""Joint discrete Weibull comparison, replay and tamper tests (#90)."""
import json
import random
import unittest
from collections import Counter
from pathlib import Path

from mpmath import mp

from dweibull_joint import verify, replay
from verifier import bits, decode

FIXTURES = Path(__file__).with_name("dweibull_joint.jsonl")


def reference(xs, words):
    # Compare at high precision by differentiating the original log masses.
    with mp.workprec(256):
        def likelihood(q, beta):
            return mp.fsum(mp.log(q**(x**beta) - q**((x+1)**beta)) for x in xs)

        def score(q, beta):
            return (mp.diff(lambda p: likelihood(p, beta), q),
                    mp.diff(lambda b: likelihood(q, b), beta))

        start = tuple(mp.mpf(decode(words[k])) for k in ("shape1", "shape2"))
        q, b = mp.findroot(score, start)
        return dict(shape1=bits(float(q)), shape2=bits(float(b)))


def examples():
    for xs in ([0], [4, 4], [0, 1], [4, 5, 5], [0, 2], [1, 3],
               [1, 2, 3, 4, 5], [0, 1, 4], [0, 2**62], [2**62, 2**62+2]):
        yield verify(xs)


class Joint(unittest.TestCase):
    def test_invalid(self):
        for xs in ([], [-1, 2], [False], [0., 1.], [2**63]):
            self.assertEqual(verify(xs), dict(outcome="invalid_input"))

    def test_limits(self):
        for xs, face in [([7, 7], "point_mass"), ([0, 1], "bernoulli"), ([1, 2], "adjacent")]:
            result = verify(xs)
            self.assertEqual((result["outcome"], result["face"]), ("unattained", face))
            self.assertFalse(replay(dict(result, face="wrong")))

    def test_rounding(self):
        for xs in ([0, 2], [1, 3], [0, 1, 4], [1, 2, 3, 4, 5], [1, 1, 3, 5]):
            result = verify(xs)
            self.assertTrue(replay(result))
            self.assertEqual(result, verify(reversed(xs)))
            words = result["words"]
            self.assertEqual(words, reference(xs, words))
            for k in words:
                altered = {**words, k: f"{int(words[k], 16)^1:016x}"}
                self.assertFalse(replay(dict(result, words=altered)))
            self.assertFalse(replay(dict(result, point=[[0, 0], [1, 0]])))

    def test_budget_and_domain(self):
        self.assertEqual(verify([0, 3], ())["decision"], "inconclusive")
        result = verify([2**62, 2**62+2])
        self.assertEqual(result["words"]["shape1"], bits(1.))
        self.assertFalse(result["candidate_in_domain"])
        self.assertTrue(replay(result))

    def test_fixture(self):
        rows = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
        self.assertEqual(rows, list(examples()))
        self.assertTrue(all(map(replay, rows)))


def campaign():
    rng = random.Random(90)
    counts = Counter()
    for n in (2, 5, 20, 64):
        for top in (5, 100, 2**62):
            for _ in range(10):
                result = verify([rng.randrange(top+1) for _ in range(n)])
                if not replay(result):
                    raise AssertionError(result)
                counts[result.get("decision", result["outcome"])] += 1
    return counts


if __name__ == "__main__":
    print(campaign())
