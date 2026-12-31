"""Joint discretized normal comparison, replay and tamper tests (#90)."""
from collections import Counter
import json
from pathlib import Path
import random
import unittest

from mpmath import mp

from dnorm_joint import verify, replay
from verifier import bits, decode

FIXTURES = Path(__file__).with_name("dnorm_joint.jsonl")
LOW, HIGH = -2**63, 2**63-1


def reference(xs, words):
    # Independently differentiate the original likelihood in public parameters.
    with mp.workprec(256):
        def likelihood(m, s):
            return mp.fsum(mp.log(mp.ncdf(k+1, m, s)-mp.ncdf(k, m, s)) for k in xs)

        def score(m, s):
            return mp.diff(lambda v: likelihood(v, s), m), mp.diff(lambda v: likelihood(m, v), s)

        start = tuple(mp.mpf(decode(words[k])) for k in ("mean", "sd"))
        m, s = mp.findroot(score, start)
        return dict(mean=bits(float(m)), sd=bits(float(s)))


def examples():
    for xs in ([LOW], [-3, -3], [-1, 0, 0], [HIGH-1, HIGH], [-2, 1],
               [0, 1, 3], [-5, -4, -4, 7], [2**52, 2**52+2],
               [HIGH-2, HIGH], [LOW, HIGH], [LOW, 3, HIGH]):
        yield verify(xs)


class Joint(unittest.TestCase):
    def test_invalid(self):
        for xs in ([], [False], [0., 1.], [LOW-1], [HIGH+1]):
            self.assertEqual(verify(xs), dict(outcome="invalid_input"))

    def test_limits(self):
        for xs, face in [([-7, -7], "point_mass"), ([-1, 0], "adjacent")]:
            result = verify(xs)
            self.assertEqual((result["outcome"], result["face"]), ("unattained", face))
            self.assertFalse(replay(dict(result, face="wrong")))

    def test_rounding(self):
        for xs in ([0, 2], [-3, -1], [-4, 0, 3], [0, 0, 1, 3], [-5, -4, -4, 7]):
            result = verify(xs)
            self.assertTrue(replay(result))
            self.assertEqual(result, verify(reversed(xs)))
            words = result["words"]
            self.assertEqual(words, reference(xs, words))
            for key in words:
                self.assertFalse(replay(dict(result, words=dict(words, **{key: bits(0.)}))))
            self.assertFalse(replay(dict(result, point=[[1, 0], [1, 0]])))
            self.assertFalse(replay(dict(result, point=[[0, 0], [0, 0]])))

    def test_symmetry(self):
        self.assertEqual(verify([LOW, HIGH])["words"]["mean"], bits(0.))
        for k in (2**52, 2**52+1):
            result = verify([k, k+2])
            self.assertEqual(result["words"]["mean"], bits(2**52+2))
            self.assertEqual(result["words"]["sd"], verify([0, 2])["words"]["sd"])
            self.assertTrue(replay(result))

    def test_budget(self):
        self.assertEqual(verify([0, 3], ())["decision"], "inconclusive")

    def test_fixture(self):
        rows = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
        self.assertEqual(rows, list(examples()))
        self.assertTrue(all(map(replay, rows)))


def campaign():
    rng = random.Random(90)
    counts = Counter()
    for n in (2, 5, 20, 64):
        for low, high in ((-2, 2), (HIGH-100, HIGH), (LOW, HIGH)):
            for _ in range(10):
                result = verify([rng.randint(low, high) for _ in range(n)])
                if not replay(result):
                    raise AssertionError(result)
                counts[result.get("decision", result["outcome"])] += 1
    return counts


if __name__ == "__main__":
    print(campaign())
