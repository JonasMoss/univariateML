"""Independent public coefficient checks for three joint profiles."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

import profiles
from transformed import verify, replay
from verifier import bits

TINY, TOP = math.ulp(0.), sys.float_info.max
FIXTURES = Path(__file__).with_name("joint_profiles.jsonl")


def reference(data, family, held):
    x = list(map(mp.mpf, data))
    n = len(x)
    if family == "gompertz":
        def score(b):
            return sum(x)/n + 1/b - sum(v*mp.exp(b*v) for v in x)/sum(mp.expm1(b*v) for v in x)
    else:
        k = mp.mpf(held["shape1"])
        y = [mp.log(v) if family == "trgamma" else -mp.log(v) for v in x]

        def score(p):
            w = [mp.exp(p*v) for v in y]
            return 1/p + k*(sum(y)/n - mp.fdot(y,w)/sum(w))

    lo, hi = mp.mpf(0), mp.mpf(1)
    while score(hi) > 0:
        hi *= 2
    for _ in range(120):
        mid = (lo+hi)/2
        if score(mid) > 0:
            lo = mid
        else:
            hi = mid
    assert float(lo) == float(hi)
    if family == "gompertz":
        return dict(b=mid, a=n*mid/sum(mp.expm1(mid*v) for v in x))
    scale = (sum(mp.exp(mid*v) for v in y)/(n*k))**(1/mid)
    return dict(shape2=mid, scale=scale if family == "trgamma" else 1/scale)


def records():
    for x in ([0.,0.], [1.], [0.,1.], [0.,0.,1.], [0.,1.,2.],
              [1.,math.nextafter(1.,2.)], [TINY,1.], [TINY,TOP], [TINY,2*TINY]):
        yield verify(x, "gompertz")
    for f in ("trgamma","invtrgamma"):
        for k in (.25, TINY, TOP):
            yield verify([1.,2.], f, held={"shape1":k})
    yield verify([1.,2.,3.], "gompertz", candidate={"a":0., "b":1.})


def boundaries():
    for x in ([], [-1.,2.], [math.inf], [math.nan]):
        assert verify(x, "gompertz")["outcome"] == "invalid_input"
    for x in ([0.], [2.,2.]):
        assert verify(x, "gompertz")["outcome"] == "unbounded"
    for x in ([0.,1.], [0.,0.,1.]):
        assert verify(x, "gompertz")["outcome"] == "unattained"
    assert verify([0.,1.,2.], "gompertz")["decision"] == "certified"
    assert verify([TINY,2*TINY], "gompertz")["decision"] == "out_of_range"
    near = verify([TINY,1.], "gompertz")
    assert near["decision"] == "certified"
    assert near["coefficients"]["b"]["candidate"] == bits(12*TINY)
    assert near["coefficients"]["a"]["candidate"] == bits(2.)
    assert verify([1.,1.01], "gompertz", precisions=(64,))["decision"] == "inconclusive"
    assert verify([1.,1.01], "gompertz")["decision"] == "certified"
    for x,key in (([1.,math.nextafter(1.,2.)],"a"), ([TINY,TOP],"b")):
        r = verify(x,"gompertz")
        assert r["decision"] == "certified" and not r["candidate_in_domain"]
        assert r["coefficients"][key]["candidate"] == bits(0.)
    for f,base in (("trgamma","weibull"),("invtrgamma","invweibull")):
        h = {"shape1":1.}
        assert verify([0.,1.],f,held=h)["outcome"] == "invalid_input"
        assert verify([1.,1.],f,held=h)["outcome"] == "unbounded"
        assert verify([1.,2.],f,held={"shape1":TINY})["decision"] == "out_of_range"
        expected = "out_of_range" if f == "invtrgamma" else "certified"
        assert verify([1.,2.],f,held={"shape1":TOP})["decision"] == expected
        for x in ([1.,2.,4.], [TINY,TOP], [1.,math.nextafter(1.,2.)]):
            r = verify(x,f,held=h)
            other = profiles.verify(x,base)
            assert r["decision"] == other["decision"] == "certified"
            for name, old in zip(("shape2","scale"),profiles.NAMES[base]):
                assert r["coefficients"][name]["candidate"] == other["coefficients"][old]["candidate"]


def check():
    rng = random.Random(9103)
    counts = Counter()
    wrong = 0
    for n in (2,5,12,30):
        for k in (.125,.75,1.,5.):
            x = [rng.uniform(.5,2.) for _ in range(n)]
            for f in ("gompertz","trgamma","invtrgamma"):
                h = {} if f == "gompertz" else {"shape1":k}
                r = verify(x,f,held=h)
                assert r["decision"] == "certified" and r["candidate_in_domain"]
                counts[r["precision"]] += 1
                with mp.workprec(240):
                    expected = {key:float(v) for key,v in reference(x,f,h).items()}
                for key,v in expected.items():
                    assert r["coefficients"][key]["candidate"] == bits(v)
                    for side in (-math.inf,math.inf):
                        p = dict(expected)
                        p[key] = math.nextafter(v,side)
                        bad = verify(reversed(x),f,held=h,candidate=p)
                        assert bad["decision"] == bad["coefficients"][key]["decision"] == "excluded"
                        wrong += 1
    boundaries()
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved == list(records())
    for r in saved:
        replay(r)
    print(counts, wrong, "wrong neighbours excluded")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
