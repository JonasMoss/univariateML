"""Cross-family exact rounding, replay and adjacent-word challenges."""
import json
import math
import random
import sys
import unittest
from fractions import Fraction as Q
from pathlib import Path

from exact import nearest, replay, verify
from verifier import OVERFLOW, bits, cell, check_exact, decode

TINY = math.ulp(0.)
TOP = sys.float_info.max
FIXTURES = Path(__file__).with_name("exact.jsonl")
MASKS = [
    ("exp", {}), ("invexp", {}), ("rayleigh", {}),
    ("pois", {}), ("geom", {}), ("binom", {"size": 100}),
    ("nbinom", {"size": .375}),
    ("norm", {}), ("norm", {"mean": -.5}), ("norm", {"sd": 1.}),
    ("hnorm", {}), ("hnorm", {"mu": -1.}), ("hnorm", {"sigma": 2.}),
    ("invgauss", {}), ("invgauss", {"mean": 1.}), ("invgauss", {"shape": 2.}),
]


def fixtures():
    for f,h in MASKS:
        yield verify([1,2,4], f, held=h)
    yield verify([2**53+1,2**53+2], "pois")
    yield verify([0.,TINY], "norm")
    yield verify([1.,math.nextafter(1.,2.)], "norm", held={"sd":1.},
                 candidate={"mean":math.nextafter(1.,2.)})
    yield verify([0,0], "binom", held={"size":0})
    yield verify([0.,1.], "rayleigh")
    yield verify([TINY], "exp")
    yield verify([1.,1.], "invgauss")
    yield verify([-1.], "invexp")


class ExactRounding(unittest.TestCase):
    def test_all_masks(self):
        rng = random.Random(910)
        checked = 0
        for f,h in MASKS:
            for n in (3,16,33,100):
                for _ in range(4):
                    x = ([rng.randrange(101) for _ in range(n)]
                         if f in ("pois","geom","binom","nbinom")
                         else [rng.uniform(.125,4.) for _ in range(n)])
                    r = verify(x,f,held=h)
                    self.assertEqual(r["decision"], "certified")
                    self.assertTrue(r["candidate_in_domain"])
                    p = {k:decode(c["candidate"]) for k,c in r["coefficients"].items()}
                    self.assertEqual(verify(reversed(x),f,held=h,candidate=p)["decision"],
                                     "certified")
                    for k,v in p.items():
                        for direction in (-math.inf,math.inf):
                            bad = dict(p)
                            bad[k] = math.nextafter(v,direction)
                            wrong = verify(x,f,held=h,candidate=bad)
                            self.assertEqual(wrong["decision"], "excluded")
                            self.assertEqual(wrong["coefficients"][k]["decision"], "excluded")
                            checked += 1
        self.assertEqual(checked, 608)

    def test_cut_ownership(self):
        for z in (0., TINY, math.nextafter(sys.float_info.min,0.), sys.float_info.min,
                  .5, 1., math.nextafter(1.,2.), 2.**1023, TOP):
            cut = cell(z).upper
            for target in (cut, (Q(z)+cut)/2, cut+(cut-Q(z))/2):
                expected = (z if cell(z).decide(target,target)=="certified"
                            else math.nextafter(z,math.inf))
                self.assertEqual(bits(nearest(target)),bits(expected))
                self.assertEqual(bits(nearest(-target)),bits(-expected))
                self.assertEqual(bits(nearest(target**2,True)),bits(expected))
        self.assertEqual(nearest(OVERFLOW-1),TOP)
        self.assertEqual(nearest(OVERFLOW**2,True),math.inf)

    def test_random_rounding(self):
        rng = random.Random(911)
        for _ in range(500):
            v = Q(rng.getrandbits(110)+1,rng.getrandbits(110)+1)*Q(2)**rng.randrange(-2180,2050)
            for sqrt in (False,True):
                z = nearest(v,sqrt)
                if math.isfinite(z):
                    self.assertEqual(check_exact(z,v,sqrt=sqrt)["decision"],"certified")
                else:
                    self.assertGreaterEqual(v,OVERFLOW**2 if sqrt else OVERFLOW)

    def test_large_replay(self):
        rng = random.Random(912)
        x = [rng.uniform(.5,1.) for _ in range(1001)]
        for f in ("invexp","invgauss"):
            record = verify(x,f)
            self.assertEqual(record["decision"], "certified")
            replay(json.loads(json.dumps(record)))
        record = verify([2**16000],"pois")
        self.assertEqual(record["decision"], "out_of_range")
        replay(json.loads(json.dumps(record)))

    def test_boundaries(self):
        for f,x,h in [("norm",[0.,TINY],{}),("nbinom",[2],{"size":TINY}),
                      ("geom",[2**1076],{})]:
            r = verify(x,f,held=h)
            self.assertEqual(r["decision"],"certified")
            self.assertFalse(r["candidate_in_domain"])
        self.assertEqual(verify([-TINY,0.],"norm")["coefficients"]["mean"]["candidate"],
                         bits(-0.))
        self.assertEqual(verify([TOP],"hnorm",held={"mu":-TOP})["decision"],"out_of_range")
        self.assertEqual(verify([1,2],"pois",candidate={"lambda":0.})["decision"],"excluded")
        for candidate in ({"mean":1.},{"mean":1.,"sd":math.inf}):
            with self.assertRaises(ValueError):
                verify([1.,2.],"norm",candidate=candidate)

    def test_replay(self):
        records = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
        self.assertEqual(records,list(fixtures()))
        for r in records:
            replay(r)
            r["outcome"] = "tampered"
            with self.assertRaises(ValueError):
                replay(r)
