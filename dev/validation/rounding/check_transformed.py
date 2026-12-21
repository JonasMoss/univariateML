"""Cross-family checks for binary64 transformed fits. Requires mpmath and python-flint."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

from transformed import PARAMS, replay, verify
from verifier import bits, decode

TINY, TOP = math.ulp(0.), sys.float_info.max
UP, DOWN = math.nextafter(1.,2.), math.nextafter(1.,0.)
FIXTURES = Path(__file__).with_name("transformed.jsonl")


def solve(score):
    # Independently solve a decreasing equation by ordinary real bisection.
    lo,hi = mp.mpf(0),mp.mpf(1)
    if score(hi)>0:
        e = 1
        while score(mp.mpf(2)**e)>0:
            e *= 2
        low = e//2
        while low+1<e:
            m = (low+e)//2
            if score(mp.mpf(2)**m)>0:
                low = m
            else:
                e = m
        lo,hi = mp.mpf(2)**low,mp.mpf(2)**e
    for _ in range(120):
        mid = (lo+hi)/2
        if score(mid)>0:
            lo = mid
        else:
            hi = mid
    assert float(lo)==float(hi)
    return (lo+hi)/2


def reference(x,f,h):
    """Use absolute logs, textbook sample moments and a separate shape solve."""
    first,second = PARAMS[f]
    x = list(map(mp.mpf,x))
    h = {k:mp.mpf(v) for k,v in h.items()}
    n = len(x)
    if f in ("lnorm","logitnorm"):
        y = [mp.log(v if f=="lnorm" else v/(1-v)) for v in x]
        a = h.get(first,sum(y)/n)
        b = mp.sqrt(sum((v-a)**2 for v in y)/n)
    elif f=="pareto":
        b = h.get(second,min(x))
        a = n/sum(mp.log(v)-mp.log(b) for v in x)
    elif f=="power":
        a = h.get(first,max(x))
        b = n/sum(mp.log(a)-mp.log(v) for v in x)
    else:
        y = {"gamma":lambda v:v, "invgamma":lambda v:1/v,
             "lgamma":mp.log, "naka":lambda v:v*v}[f]
        data = list(map(y,x))
        m = sum(data)/n
        ell = sum(map(mp.log,data))/n
        if first in h:
            a = h[first]
        elif second in h and f!="naka":
            rate = 1/h[second] if f=="gamma" else h[second]
            a = solve(lambda k: ell+mp.log(rate)-mp.digamma(k))
        else:
            c = h.get(second,m)
            a = solve(lambda k: 1+ell-m/c+mp.log(k/c)-mp.digamma(k))
        b = {"gamma":m/a, "invgamma":a/m, "lgamma":a/m, "naka":m}[f]
    return {k:bits(float(v)) for k,v in ((first,a),(second,b)) if k not in h}


def ordinary():
    rng = random.Random(9008)
    for f,(a,b) in PARAMS.items():
        for h in ({},{a:8. if f=="power" else 1.25},{b:1. if f=="pareto" else .625}):
            for n in (3,10,32,100):
                for _ in range(2):
                    x = [rng.uniform(.01,.99) if f=="logitnorm" else rng.uniform(1.01,7.)
                         for _ in range(n)]
                    yield x,f,h


def edges():
    for f in PARAMS:
        if f=="logitnorm":
            yield [.5,math.nextafter(.5,1.)],f,{}
            yield [TINY,DOWN],f,{}
        else:
            yield [UP,math.nextafter(UP,2.)],f,{}
            yield [math.nextafter(TOP,0.),TOP],f,{}
            yield [UP if f=="lgamma" else TINY,TOP],f,{}
    yield [.25,.5,.75],"logitnorm",{}
    yield [.125,.5,16.],"lnorm",{}
    yield [1.,UP],"gamma",{"shape":1.}
    yield [TINY,2*TINY],"gamma",{}
    yield [TINY,2*TINY],"naka",{}
    yield [TINY,TOP],"invgamma",{}
    yield [TINY],"invgamma",{"alpha":TINY}
    yield [TOP],"gamma",{"shape":TINY}
    yield [1.],"gamma",{"scale":TINY}
    yield [4.],"naka",{"scale":math.nextafter(16.,17.)}


def records():
    for f in PARAMS:
        x = [.25,.5,.75] if f=="logitnorm" else [2.,3.,4.]
        yield verify(x,f)
    yield verify([1.,UP],"invgamma",precisions=(96,))
    yield verify([1.,UP],"gamma",held={"shape":1.},candidate={"scale":UP})
    yield verify([TINY,2*TINY],"gamma")
    yield verify([TOP],"gamma",held={"shape":TINY})
    yield verify([2.],"naka",held={"scale":4.})
    yield verify([1.,2.],"pareto",held={"b":2.})


def check():
    counts = Counter()
    neighbours = 0
    for group,cases in (("ordinary",ordinary()),("edge",edges())):
        for x,f,h in cases:
            r = verify(x,f,held=h)
            counts[group,r["decision"],r["precision"]] += 1
            with mp.workprec(240 if group=="ordinary" else 512):
                expected = reference(x,f,h)
            words = {k:(bits(math.inf) if c["decision"]=="out_of_range" else c["candidate"])
                     for k,c in r["coefficients"].items()}
            assert words==expected, (x,f,h,words,expected)
            if r["decision"]=="out_of_range":
                assert group=="edge" and bits(math.inf) in words.values()
                continue
            assert r["decision"]=="certified", (x,f,h,r)
            p = {k:decode(v) for k,v in words.items()}
            assert verify(reversed(x),f,held=h,candidate=p)["decision"]=="certified"
            for k,v in p.items():
                for d in (-math.inf,math.inf):
                    w = math.nextafter(v,d)
                    if math.isfinite(w):
                        bad = verify(x,f,held=h,candidate=dict(p,**{k:w}))
                        assert bad["decision"]=="excluded", (x,f,h,k,w,bad)
                        assert bad["coefficients"][k]["decision"]=="excluded"
                        neighbours += 1
    for f,(a,b) in PARAMS.items():
        for x in ([],[math.nan],[math.inf],[0.]):
            assert verify(x,f)["outcome"]=="invalid_input"
        x = [.5] if f=="logitnorm" else [2.]
        assert verify(x,f)["outcome"]=="unbounded"
        assert verify(x,f,held={b:0.})["outcome"]=="invalid_input"
        for kwargs in (dict(held={a:1.,b:1.}),dict(candidate={a:1.}),
                       dict(candidate={a:math.inf,b:1.})):
            try:
                verify(x,f,**kwargs)
            except ValueError:
                continue
            raise AssertionError((f,kwargs))
    assert verify([1.,UP],"invgamma",precisions=(96,))["decision"]=="inconclusive"
    assert verify([1.,UP],"gamma",held={"shape":1.})["coefficients"]["scale"]["candidate"]==bits(1.)
    assert verify([TINY,2*TINY],"gamma")["candidate_in_domain"] is False
    assert verify([TOP],"gamma",held={"shape":TINY})["decision"]=="out_of_range"
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved==list(records())
    for r in saved:
        replay(r)
    print(counts, neighbours, "neighbours excluded")


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
