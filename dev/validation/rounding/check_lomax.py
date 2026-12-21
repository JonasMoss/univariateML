"""Cross-check global Lomax enclosures against direct high-precision scores."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

from transformed import replay, verify
from verifier import bits

FIXTURES = Path(__file__).with_name("lomax.jsonl")
TINY = math.ulp(0.)
CROSS = float.fromhex("0x1.8da039689719cp-87")
FACE = float.fromhex("0x1.5f8bb24cac458p+8")
PEAKS = [[v]+[1.]*10+[100.]*10 for v in (CROSS, math.nextafter(CROSS, 1.))]
LIMIT = [[1.,100.,v] for v in (FACE, math.nextafter(FACE, math.inf))]
INTEGER = [[5.,500.,1910.], [7.,500.,1910.]]


def records():
    for x in INTEGER + PEAKS + LIMIT + [[1.,1.], [1.,1.,100.], [1.,100.,200.],
                                        [TINY, sys.float_info.max]]:
        yield verify(x,"lomax")
    yield verify(PEAKS[0],"lomax",precisions=(64,))
    yield verify(INTEGER[0],"lomax",candidate={"lambda":1., "kappa":1.})


def endpoints(pair):
    return [mp.ldexp(mp.mpf(m),e) for m,e in pair]


def reference(x, detail):
    """Check the bracket signs, refine each root and rank all gains directly."""
    data = list(map(mp.mpf,x))
    n = len(x)
    mean = sum(data)/n

    def evaluate(r):
        k = n/sum(mp.log1p(r*v) for v in data)
        derivative = n/r-(1+k)*sum(v/(1+r*v) for v in data)
        return derivative, k

    candidates = [(mp.mpf(0), "exponential", {})]
    previous = mp.mpf(0)
    for i, entry in enumerate(detail["stationary"]):
        lo,hi = endpoints(entry["rate"])
        assert previous < lo < hi
        previous = hi
        direction = 1 if entry["kind"] == "peak" else -1
        assert direction*evaluate(lo)[0] > 0 > direction*evaluate(hi)[0]
        if direction < 0:
            continue
        for _ in range(55):
            mid = (lo+hi)/2
            if evaluate(mid)[0] > 0:
                lo = mid
            else:
                hi = mid
        r = (lo+hi)/2
        k = evaluate(r)[1]
        gain = mp.log(k*r*mean)+1-(1+k)*sum(mp.log1p(r*v) for v in data)/n
        lower,upper = endpoints(entry["gain"])
        assert lower <= gain <= upper
        candidates.append((gain,i,{"lambda":float(r),"kappa":float(k)}))
    _,winner,fit = max(candidates,key=lambda row:row[0])
    assert detail["winner"] == winner
    if fit:
        for _,index,other in candidates:
            if other and index != winner:
                assert verify(x,"lomax",candidate=other)["decision"] == "excluded"
    return fit


def check():
    for x in ([], [0.,1.], [-1.,2.], [math.inf], [math.nan]):
        assert verify(x,"lomax")["outcome"] == "invalid_input"
    for x in ([1.], [1.,1.], [1.,2.], [1.]*4+[6.], [1.,100.,200.]):
        assert verify(x,"lomax")["outcome"] == "unattained"
    for x in PEAKS:
        r = verify(x,"lomax",precisions=(64,))
        assert r["decision"] == "inconclusive" and r["detail"]["winner"] is None
    for samples, winners in ((INTEGER,[2,0]), (PEAKS,[2,0]), (LIMIT,["exponential",1])):
        for x,expected in zip(samples,winners):
            detail = verify(x,"lomax")["detail"]
            assert detail["winner"] == expected
            assert len(detail["stationary"]) == (2 if samples is LIMIT else 3)
    for x in ([TINY,sys.float_info.max], [TINY,TINY,100*TINY]):
        assert verify(x,"lomax")["decision"] == "out_of_range"

    rng = random.Random(961)
    samples = [sorted(2.**rng.uniform(-8,8) for _ in range(n))
               for n in (3,5,8,12) for _ in range(6)]
    counts = Counter()
    wrong = 0
    for x in samples + INTEGER + PEAKS + LIMIT:
        r = verify(x,"lomax")
        counts[r["outcome"],r["precision"]] += 1
        with mp.workprec(320):
            fit = reference(x,r["detail"])
        if not fit:
            assert r["outcome"] == "unattained"
            continue
        assert r["decision"] == "certified" and r["candidate_in_domain"]
        assert verify(reversed(x),"lomax",candidate=fit)["decision"] == "certified"
        for name,v in fit.items():
            assert r["coefficients"][name]["candidate"] == bits(v)
            for side in (-math.inf, math.inf):
                bad = dict(fit)
                bad[name] = math.nextafter(v,side)
                result = verify(x,"lomax",candidate=bad)
                assert result["decision"] == result["coefficients"][name]["decision"] == "excluded"
                wrong += 1
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved == list(records())
    for r in saved:
        replay(r)
    print(counts, wrong, "wrong neighbours excluded")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
