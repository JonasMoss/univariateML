"""Check log-logistic binary64 enclosures and Arb fallback."""
import math
import random
import sys
from collections import Counter
from fractions import Fraction

from check_logistic64 import batch
from check_llogistic import KEYS, UP, cases, pair
from flint import arb, ctx
from llogistic import enclosures, verify
from profiles import rational
from verifier import bits, cell, decode


def fit64(sample, exe="/tmp/logis64"):
    x = list(map(float,sample))
    outcome, values, _ = next(batch(exe,[x],"llogis"))
    source = "native"
    if outcome == "inconclusive":
        record = verify(x)
        source = "arb"
        outcome = record.get("decision",record["outcome"])
        if outcome == "certified":
            values = tuple(map(decode,pair(record)))
    result = dict(outcome=outcome,source=source)
    if values is not None:
        result.update(pair=values,in_domain=min(values)>0)
    return result


def reference(x):
    # Check even symmetric scales with the independently transformed profile.
    with ctx.workprec(256):
        balls = next(enclosures(sorted(x),"profile",{"passes":0},max_radius=arb(2)**-120))
        return [(rational(b.lower()),rational(b.upper())) for b in balls]


def check(exe):
    rng = random.Random(9565)
    corpus = list(cases())
    for n in (*range(7,18),31,32,33,127,128,129,255,256,257):
        for _ in range(20):
            corpus.append(("blocks",[math.exp(rng.gauss(0.,1.)) for _ in range(n)]))
    for k in (-199,0,199):
        unit = math.ldexp(1.,k)
        corpus.append(("narrow",[unit*(1+i*2.**-52) for i in range(17)]))
        corpus.append(("wide",[2.**-200,2.**200,unit]*5))
    counts = Counter()
    results = batch(exe,[y for _,x in corpus for y in (x,x[::-1])],"llogis")
    for group,x in corpus:
        ref = None
        for sample in (x,x[::-1]):
            outcome, values, bounds = next(results)
            counts[group,outcome] += 1
            if outcome == "inconclusive":
                result = fit64(sample,exe)
                assert result["source"]=="arb" and result["outcome"]=="certified"
                oracle = verify(sample,method="profile")
                assert oracle["decision"]=="certified"
                assert tuple(map(bits,result["pair"])) == pair(oracle)
                continue
            assert outcome=="certified" and min(values)>0
            if ref is None:
                ref = reference(x)
            for key,v,(lo,hi),(l,r) in zip(KEYS,values,bounds,ref):
                assert lo <= l <= r <= hi, (x,key,lo,l,r,hi)
                assert bits(v)==bits(float(l))==bits(float(r))
                assert cell(v).decide(lo,hi)=="certified"
                for direction in (-math.inf,math.inf):
                    assert cell(math.nextafter(v,direction)).decide(lo,hi)=="excluded"
    assert next(results,None) is None
    for x in ([],[0.,1.],[-1.],[math.inf],[math.nan]):
        assert fit64(x,exe)["outcome"]=="invalid_input"
    assert fit64([1.,1.],exe)["outcome"]=="unbounded"
    assert fit64([1.,2.,4.],exe)["source"]=="native"
    assert fit64([UP,math.nextafter(UP,2.)],exe)["source"]=="native"
    # Check both parities and a binade transition at every supported exponent.
    pairs = []
    for k in range(-200,200):
        for base in (1., UP, math.nextafter(2.,1.)):
            low = math.ldexp(base,k)
            pairs.append([low,math.nextafter(low,math.inf)])
    for (a,b),(outcome,values,bounds) in zip(pairs,batch(exe,pairs,"llogis"),strict=True):
        assert outcome=="certified" and values[1]==a
        lo,hi = bounds[1]
        a,b = Fraction(a),Fraction(b)
        assert a < lo < hi < (a+b)/2
        assert lo**2 < a*b < hi**2
    for group in ("ordinary","large","blocks","narrow","wide"):
        assert counts[group,"inconclusive"] == 0
    print(exe,counts)


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/logis64")
