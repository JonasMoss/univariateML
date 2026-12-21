"""Exercise all ten one-free fits and compare to independent mpmath solutions."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

from held import PARAMS, verify, replay
from verifier import bits, decode

FIXTURES = Path(__file__).with_name("held.jsonl")
TINY, TOP = math.ulp(0.), sys.float_info.max
UP = math.nextafter(1.,2.)


def cases():
    rng = random.Random(9010)
    for f,names in PARAMS.items():
        for k in names:
            for n in (3,8,17,40):
                for _ in range(4):
                    x = [rng.gauss(0.,1.) for _ in range(n)]
                    if f not in ("logis","gumbel"):
                        x = [math.exp(v) for v in x]
                    h = {k:rng.uniform(.4,2.5)}
                    if f=="frechet":
                        h["mu"] = -.375
                    yield "ordinary",x,f,h
    for f,names in PARAMS.items():
        for k in names:
            for x in ([2.], [1.,UP], [1.,1.,1.,UP], [1.,2.,4.], [TINY,TOP]):
                yield "edge",x,f,{k:1.}
    for x,f,h in [
            ([UP,math.nextafter(UP,2.)],"weibull",{"shape":1.}),
            ([1.,UP],"logis",{"scale":1.}),
            ([-TINY,0.],"logis",{"scale":1.}),
            ([-1.,0.,1.],"logis",{"scale":TINY}),
            ([1.,2.,3.,7.],"logis",{"scale":TINY}),
            ([1.,UP],"llogis",{"shape":TOP}),
            ([1.,UP],"weibull",{"shape":TINY}),
            ([1.,2.],"gumbel",{"sigma":TOP}),
            ([1.,UP],"gumbel",{"sigma":TOP}),
            ([1.,UP],"frechet",{"mu":-TINY,"sigma":1.}),
            ([1.],"frechet",{"mu":-TINY,"lambda":1.}),
            ([1.,2.],"frechet",{"mu":-1.,"lambda":2.}),
            ([TINY]+[0.]*8,"logis",{"location":0.})]:
        yield "special",x,f,h


def reference(sample,f,h):
    # Closed-form power means and Gumbel location. Otherwise bisect a
    # conditional equation on the original measurement or log scale.
    with mp.workprec(220):
        x = [mp.mpf(v)-(h["mu"] if f=="frechet" else 0.) for v in sample]
        n = len(x)
        if f=="gumbel" and "sigma" in h:
            s = mp.mpf(h["sigma"])
            return float(-s*mp.log(sum(mp.exp(-v/s) for v in x)/n))
        if (f=="weibull" and "shape" in h) or (f=="frechet" and "lambda" in h):
            k = mp.mpf(h["shape"] if f=="weibull" else -h["lambda"])
            return float((sum(v**k for v in x)/n)**(1/k))
        if f in ("logis","llogis") and ("shape" in h or "location" not in h and f=="logis"):
            y = x if f=="logis" else list(map(mp.log,x))
            s = mp.mpf(h["scale"]) if f=="logis" else 1/mp.mpf(h["shape"])
            lo,hi = min(y),max(y)

            def residual(a):
                return sum(1/(1+mp.exp((a-v)/s)) for v in y)-mp.mpf(n)/2
        else:
            if f in ("gumbel","logis"):
                y = [v-next(iter(h.values())) for v in x]
            else:
                a = h["sigma" if f=="frechet" else "scale"]
                y = [mp.log(v/a)*(-1 if f=="weibull" else 1) for v in x]
            lo,hi = mp.mpf(0),mp.mpf(1)

            def residual(b):
                if f in ("logis","llogis"):
                    return n/b-sum(v*mp.tanh(b*v/2) for v in y)
                return n/b+sum(v*(mp.exp(-b*v)-1) for v in y)
            while residual(hi)>0:
                hi *= 2
        for _ in range(100):
            mid = (lo+hi)/2
            if residual(mid)>0:
                lo = mid
            else:
                hi = mid
        if f=="llogis" and "shape" in h:
            lo,hi = mp.exp(lo),mp.exp(hi)
        elif (f=="logis" and "location" in h) or f=="gumbel":
            lo,hi = 1/hi,1/lo
        assert float(lo)==float(hi)
        return float(lo)


def check():
    counts = Counter()
    neighbours = 0
    for group,x,f,h in cases():
        r = verify(x,f,held=h)
        assert r.get("decision")=="certified", (x,f,h,r)
        v = decode(r["candidate"])
        if group=="ordinary":
            assert bits(reference(x,f,h))==bits(v), (x,f,h,v)
        assert verify(reversed(x),f,held=h,candidate=v)["decision"]=="certified"
        for d in (-math.inf,math.inf):
            w = math.nextafter(v,d)
            if math.isfinite(w):
                assert verify(x,f,held=h,candidate=w)["decision"]=="excluded", (x,f,h,w)
                neighbours += 1
        counts[group,r["precision"]] += 1
    for f,names in PARAMS.items():
        for k in names:
            for bad in ([],[math.inf],[math.nan]):
                assert verify(bad,f,held={k:1.})["outcome"]=="invalid_input"
            if f not in ("logis","gumbel"):
                assert verify([0.],f,held={k:1.})["outcome"]=="invalid_input"
            if k not in ("location","mu"):
                assert verify([1.],f,held={k:0.})["outcome"]=="invalid_input"
            result = verify([1.,1.],f,held={k:1.})
            if k in ("location","mu") or (f not in ("logis","gumbel") and k in ("scale","sigma")):
                assert result["outcome"]=="unbounded"
            else:
                assert result["candidate"]==bits(1.)
    assert verify([1.,UP],"weibull",held={"shape":1.})["candidate"]==bits(1.)
    assert verify([-TINY,0.],"logis",held={"scale":1.})["candidate"]==bits(-0.)
    assert verify([TINY]+[0.]*8,"logis",held={"location":0.})["candidate_in_domain"] is False
    assert verify([TOP],"frechet",held={"mu":-TOP,"lambda":1.})["decision"]=="out_of_range"
    assert verify([1.],"frechet",held={"mu":-TINY,"sigma":1.})["decision"]=="out_of_range"
    assert verify([1.,UP],"gumbel",held={"sigma":TOP},precisions=(96,))["decision"]=="inconclusive"
    for line in FIXTURES.read_text().splitlines():
        replay(json.loads(line))
    print(counts, neighbours, "neighbours excluded")


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
