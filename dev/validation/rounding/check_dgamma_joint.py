"""Joint discretized gamma comparison, replay and tamper tests (#90)."""
import json
import random
import unittest
from collections import Counter
from pathlib import Path

from mpmath import mp

from dgamma_joint import verify, replay
from verifier import bits, decode

FIXTURES = Path(__file__).with_name("dgamma_joint.jsonl")


def reference(xs, words):
    # Independent differentiation of the original regularized interval masses.
    with mp.workprec(256):
        def likelihood(a, b):
            return mp.fsum(mp.log(mp.gammainc(a, b*x, b*(x+1), regularized=True))
                           for x in xs)

        def score(a, b):
            return (mp.diff(lambda p: likelihood(p, b), a),
                    mp.diff(lambda p: likelihood(a, p), b))

        start = tuple(mp.mpf(decode(words[k])) for k in ("shape", "rate"))
        a, b = mp.findroot(score, start)
        return dict(shape=bits(float(a)), rate=bits(float(b)))


def examples():
    for xs in ([0], [4, 4], [0, 1], [4, 5, 5], [0, 2], [1, 3],
               [1, 2, 3, 4, 5], [0, 1, 4], [0, 2**62], [1, 1, 3, 5]):
        yield verify(xs)


class Joint(unittest.TestCase):
    def test_invalid(self):
        for xs in ([], [-1, 2], [False], [0., 1.], [2**63]):
            self.assertEqual(verify(xs), dict(outcome="invalid_input"))

    def test_limits(self):
        for xs, face in [([7, 7], "point_mass"), ([0, 1], "adjacent"), ([1, 2], "adjacent")]:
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
            self.assertFalse(replay(dict(result, point=[[1, 0], [1, 0]])))
            self.assertFalse(replay(dict(result, candidate_in_domain=False)))

    def test_budget(self):
        for result in (verify([0, 3], ()), verify([2**62, 2**62+2])):
            self.assertEqual(result["decision"], "inconclusive")
            self.assertFalse(replay(result))

    def test_fixture(self):
        rows = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
        self.assertEqual(rows, list(examples()))
        self.assertTrue(all(map(replay, rows)))


def campaign():
    rng = random.Random(90)
    counts = Counter()
    for n in (2, 5, 20):
        for top in (5, 100, 2**62):
            for _ in range(10):
                result = verify([rng.randrange(top+1) for _ in range(n)])
                decision = result.get("decision", result["outcome"])
                if decision != "inconclusive" and not replay(result):
                    raise AssertionError(result)
                counts[decision] += 1
    return counts


if __name__ == "__main__":
    print(campaign())
