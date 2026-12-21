"""Cross-check 16 conditional fits against independent mpmath calculations."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

from transformed import replay, verify
from verifier import bits, decode

TINY, TOP = math.ulp(0.), sys.float_info.max
UP = math.nextafter(1.,2.)
FIXTURES = Path(__file__).with_name("conditional.jsonl")
MODELS = [
    ("laplace",{"mu":-.25}), ("dlaplace",{"location":-3}),
    ("gompertz",{"b":.5}), ("gompertz",{"a":.25}),
    ("lomax",{"lambda":.5}), ("lomax",{"kappa":1.25}),
    ("kumar",{"a":.875}), ("kumar",{"b":.75}),
    ("burr",{"shape2":1.125,"scale":1.5}),
    ("invburr",{"shape2":1.125,"scale":1.5}),
] + [(f,dict(shape2=1.25,**h)) for f in ("trgamma","invtrgamma")
     for h in ({},{"shape1":1.375},{"scale":1.625})]


def solve(score):
    lo,hi = mp.mpf(0),mp.mpf(1)
    while score(hi)>0:
        hi *= 2
    for _ in range(110):
        mid = (lo+hi)/2
        if score(mid)>0:
            lo = mid
        else:
            hi = mid
    assert float(lo)==float(hi)
    return (lo+hi)/2


def reference(sample,f,held):
    x = list(map(mp.mpf,sample))
    n = len(x)
    h = {k:mp.mpf(v) for k,v in held.items()}
    if f in ("laplace","dlaplace"):
        d = sum(abs(v-next(iter(h.values()))) for v in x)/n
        if f=="laplace":
            return {"sigma":d}
        return {"scale":d/(1+mp.sqrt(1+d*d))}
    if f=="gompertz":
        if "b" in h:
            b = h["b"]
            return {"a":n*b/sum(mp.expm1(b*v) for v in x)}
        def score(b):
            return sum(x)-h["a"]*sum((b*v-1)*mp.exp(b*v)+1 for v in x)/(b*b)
        return {"b":solve(score)}
    if f=="lomax":
        if "lambda" in h:
            return {"kappa":n/sum(mp.log(1+h["lambda"]*v) for v in x)}
        return {"lambda":solve(lambda r: n/r-(1+h["kappa"])*sum(v/(1+r*v) for v in x))}
    if f=="kumar":
        if "a" in h:
            return {"b":-n/sum(mp.log(1-v**h["a"]) for v in x)}
        logs = list(map(mp.log,x))
        def score(a):
            return n/a + sum(logs) - (h["b"]-1)*sum(
                t/(mp.exp(-a*t)-1) for t in logs)
        return {"a":solve(score)}
    p = h["shape2"]*(-1 if f.startswith("inv") else 1)
    if f in ("burr","invburr"):
        return {"shape1":n/sum(mp.log(1+(v/h["scale"])**p) for v in x)}
    y = [v**p for v in x]
    ell = sum(map(mp.log,y))/n
    m = sum(y)/n
    if "scale" in h:
        level = ell-p*mp.log(h["scale"])
        return {"shape1":solve(lambda a: level-mp.digamma(a))}
    if "shape1" in h:
        return {"scale":(m/h["shape1"])**(1/p)}
    k = solve(lambda a: mp.log(a/m)+ell-mp.digamma(a))
    return {"shape1":k,"scale":(m/k)**(1/p)}


def cases():
    rng = random.Random(9016)
    for f,h in MODELS:
        for n in (3,8,24,60):
            for _ in range(2):
                if f=="dlaplace":
                    x = [rng.randint(-25,25) for _ in range(n)]
                elif f=="laplace":
                    x = [rng.uniform(-3.,3.) for _ in range(n)]
                elif f=="kumar":
                    x = [rng.uniform(.01,.99) for _ in range(n)]
                else:
                    x = [rng.uniform(.125,3.) for _ in range(n)]
                yield x,f,h


TIES = [
    ("trgamma",[TINY]*5+[2*TINY]+[3*TINY]*2,1.5),
    ("invtrgamma",[TINY,2*TINY],45/32),
]


def records():
    for f,h in MODELS:
        x = [-4,2,5] if f=="dlaplace" else [.25,.5,.75]
        yield verify(x,f,held=h)
    for f,x,k in TIES:
        yield verify(x,f,held={"shape2":2.,"shape1":k})
    yield verify([1.,UP],"trgamma",held={"shape2":1.,"shape1":1.},candidate={"scale":UP})
    yield verify([0.],"gompertz",held={"a":1.})
    yield verify([1.],"gompertz",held={"a":2.})
    yield verify([0],"dlaplace",held={"location":0})
    yield verify([1.,TINY],"gompertz",held={"a":2.},precisions=(96,))
    yield verify([-2**4096,1-2**4096],"dlaplace",held={"location":-2**4096})


def boundaries():
    for f,h in MODELS:
        for x in ([],[math.nan],[math.inf]):
            assert verify(x,f,held=h)["outcome"]=="invalid_input"
        unsupported = [dict(h,unknown=1.)]
        if f not in ("gompertz", "kumar", "lomax"):
            unsupported.append({})
        for bad in unsupported:
            try:
                verify([.25,.5],f,held=bad)
            except ValueError:
                continue
            raise AssertionError((f,bad))
    for x,h in (([.5],{"location":1}),([1],{"location":.5})):
        assert verify(x,"dlaplace",held=h)["outcome"]=="invalid_input"
    assert verify([0],"dlaplace",held={"location":0})["outcome"]=="unattained"
    assert verify([0.],"laplace",held={"mu":0.})["outcome"]=="unbounded"
    assert verify([0.],"gompertz",held={"a":1.})["outcome"]=="multiple"
    assert verify([1.],"gompertz",held={"a":2.})["outcome"]=="unattained"
    assert verify([1.,TINY],"gompertz",held={"a":2.},precisions=(96,))["decision"]=="inconclusive"
    r = verify([1.,TINY],"gompertz",held={"a":2.})
    assert r["coefficients"]["b"]["candidate"]==bits(TINY)
    for x,f,h in [([0.,TINY],"laplace",{"mu":0.}),
                  ([TOP],"gompertz",{"b":TOP}), ([2**4096],"dlaplace",{"location":0})]:
        r = verify(x,f,held=h)
        assert r["decision"]=="certified" and not r["candidate_in_domain"]
    for x,f,h in [([TINY],"lomax",{"kappa":TINY}), ([TINY],"gompertz",{"a":TINY}),
                  ([TOP],"laplace",{"mu":-TOP}), ([TINY],"burr",{"shape2":2.,"scale":1.})]:
        assert verify(x,f,held=h)["decision"]=="out_of_range"
    for f in ("trgamma","invtrgamma"):
        assert verify([2.],f,held={"shape2":1.})["outcome"]=="unbounded"
        for extra in ({"shape1":1.},{"scale":1.}):
            assert verify([2.],f,held=dict(extra,shape2=1.))["decision"]=="certified"
    for f,x,k in TIES:
        h = {"shape2":2.,"shape1":k}
        r = verify(x,f,held=h)
        assert r["coefficients"]["scale"]["candidate"]==bits(2*TINY)
        assert verify(x,f,held=h,candidate={"scale":TINY})["decision"]=="excluded"
    assert verify([1.,UP],"trgamma",held={"shape2":1.,"shape1":1.})["coefficients"]["scale"]["candidate"]==bits(1.)


def check():
    counts = Counter()
    neighbours = 0
    for x,f,h in cases():
        r = verify(x,f,held=h)
        assert r.get("decision")=="certified" and r["candidate_in_domain"], (x,f,h,r)
        with mp.workprec(240):
            expected = {k:bits(float(v)) for k,v in reference(x,f,h).items()}
        assert {k:c["candidate"] for k,c in r["coefficients"].items()}==expected, (x,f,h,r,expected)
        p = {k:decode(v) for k,v in expected.items()}
        assert verify(reversed(x),f,held=h,candidate=p)["decision"]=="certified"
        counts[r["precision"]] += 1
        for k,v in p.items():
            for d in (-math.inf,math.inf):
                wrong = dict(p)
                wrong[k] = math.nextafter(v,d)
                bad = verify(x,f,held=h,candidate=wrong)
                assert bad["decision"]==bad["coefficients"][k]["decision"]=="excluded"
                neighbours += 1
    boundaries()
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved==list(records())
    for r in saved:
        replay(r)
    print(counts, neighbours, "wrong neighbours excluded")


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
