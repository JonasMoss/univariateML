"""Independent profile and wrong-neighbour checks for log-logistic fits."""
import json
import math
import random
import sys
from collections import Counter
from fractions import Fraction
from pathlib import Path

from flint import arb, ctx
from llogistic import enclosures, replay, verify
from profiles import rational
from verifier import bits, cell, decode

KEYS = ("shape", "scale")
FIXTURES = Path(__file__).with_name("llogistic.jsonl")
TOP, TINY = sys.float_info.max, math.ulp(0.)
UP = math.nextafter(1.,2.)


def cases():
    rng = random.Random(9501)
    for n in (3,10,32,100):
        for _ in range(30):
            yield "ordinary", [math.exp(rng.gauss(0.,1.)) for _ in range(n)]
    yield "large", [math.exp(rng.gauss(0.,1.)) for _ in range(1000)]
    for base in (1., 2.**-900, 2.**900, math.nextafter(TOP,0.)):
        v = math.nextafter(base,math.inf)
        yield "adjacent", [base,v]
        yield "adjacent", [base,base,v]
    for x in ([1.,2.,4.,8.], [1.,2.,4.], [1.,2.*UP,4.], [1.,UP,UP**2],
              [UP,math.nextafter(UP,2.)], [TINY,2*TINY], [TINY,3*TINY,7*TINY],
              [TINY,TOP], [TINY,1.,TOP], [TOP/4,TOP/2,TOP], [TINY,2*TINY,4*TINY],
              [1.]*1000+[2.], [1.]+[2.]*1000):
        yield "edge", x
    for _ in range(20):
        yield "extreme", [math.ldexp(rng.uniform(.5,1.),rng.randint(-1073,1023))
                          for _ in range(8)]


def pair(r):
    return tuple(r["coefficients"][k]["candidate"] for k in KEYS)


def check():
    counts = Counter()
    neighbours = 0
    for group,x in cases():
        joint = verify(x)
        scalar = verify(x,method="profile")
        assert joint["decision"] == scalar["decision"] == "certified", (x,joint,scalar)
        assert joint["candidate_in_domain"] and pair(joint)==pair(scalar)
        for key in KEYS:
            if key=="scale" and joint["symmetric"]:
                # Bypass the common exact shortcut for an independent comparison.
                with ctx.workprec(256):
                    _,scale = next(enclosures(sorted(x), "profile", {"passes":0},
                                              max_radius=arb(2)**-150))
                    cut = cell(decode(pair(joint)[1]))
                    assert cut.decide(rational(scale.lower()), rational(scale.upper())) == "certified"
                continue
            l,r = map(Fraction,joint["coefficients"][key]["bounds"])
            a,b = map(Fraction,scalar["coefficients"][key]["bounds"])
            assert max(l,a) <= min(r,b)
        p = list(map(decode,pair(joint)))
        assert verify(reversed(x),candidate=p)["decision"] == "certified"
        for i,key in enumerate(KEYS):
            for direction in (-math.inf, math.inf):
                wrong = p.copy()
                wrong[i] = math.nextafter(p[i], direction)
                if math.isfinite(wrong[i]):
                    rejected = verify(x,candidate=wrong)
                    assert rejected["decision"] == "excluded"
                    assert rejected["coefficients"][key]["decision"] == "excluded"
                    neighbours += 1
        counts[group,joint["precision"],joint["passes"]] += 1
    for x in ([],[0.,1.],[-1.],[math.nan],[math.inf]):
        assert verify(x)["outcome"] == "invalid_input"
    assert verify([2.,2.])["outcome"] == "unbounded"
    assert verify([1.,2.,4.])["symmetric"]
    assert not verify([1.,2.*UP,4.])["symmetric"]
    assert pair(verify([UP,math.nextafter(UP,2.)]))[1] == bits(UP)
    assert verify([2.,2.*UP],method="profile",precisions=(64,))["decision"] == "inconclusive"
    for line in FIXTURES.read_text().splitlines():
        replay(json.loads(line))
    print(counts)
    print(sum(counts.values()), "profile matches and", neighbours, "adjacent pairs excluded")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
