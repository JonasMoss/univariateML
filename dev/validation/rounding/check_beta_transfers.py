"""Public beta transfers checked by independent inverse-digamma comparisons."""
import json
import math
import random
import sys
from collections import Counter
from pathlib import Path

import mpmath as mp

from check_scores import reference
from transformed import replay, verify
from verifier import bits, cell, decode

TOP, TINY = sys.float_info.max, math.ulp(0.)
UP = math.nextafter(1.,2.)
FIXTURES = Path(__file__).with_name("beta_transfers.jsonl")
MODELS = {
    "betapr": ({"scale":2.}, "shape1", "shape2"),
    "nsbeta": ({"min":-2., "max":8.}, "shape1", "shape2"),
    "genbeta": ({"shape3":1.25, "scale":8.}, "shape1", "shape2"),
    "gb2": ({"shape2":1.5, "scale":2.}, "shape3", "shape1"),
    "fpareto": ({"shape2":1.5, "scale":2., "min":-1.}, "shape3", "shape1"),
}


def direct(x,f,h):
    # Form the actual transformed observation at high precision.
    x = mp.mpf(x)
    if f=="nsbeta":
        return (x-h["min"])/(mp.mpf(h["max"])-h["min"])
    if f=="genbeta":
        return (x/h["scale"])**h["shape3"]
    if f=="betapr":
        return x/(x+h["scale"])
    odds = ((x-h.get("min",0.))/h["scale"])**h["shape2"]
    return odds/(1+odds)


def masks(f):
    base,a,b = MODELS[f]
    yield base
    yield dict(base,**{a:1.25})
    yield dict(base,**{b:.75})


def cases():
    rng = random.Random(905)
    for f in MODELS:
        for h in masks(f):
            for n in (3,8,32,100):
                for _ in range(2):
                    yield "ordinary",f,[rng.uniform(.125,7.) for _ in range(n)],h,224
    for f,(base,a,b) in MODELS.items():
        yield "adjacent",f,[1.,UP],base,448
        for held in (a,b):
            yield "constant",f,[2.,2.],dict(base,**{held:1.}),224
    yield "wide","nsbeta",[-TOP/2,0.,TOP/2],dict(min=-TOP,max=TOP),256
    yield "wide","nsbeta",[-4.,-3.],dict(min=-6.,max=-1.),256
    yield "wide","fpareto",[TOP/2,TOP],dict(min=-TOP,scale=TOP,shape2=2.),256
    yield "wide","betapr",[TINY,TOP],dict(scale=1.),1536
    yield "wide","genbeta",[TINY,.5],dict(scale=1.,shape3=1.5),256
    yield "wide","gb2",[2.**-100,2.**100],dict(scale=1.,shape2=2.),512


def records():
    for f in MODELS:
        for h in masks(f):
            yield verify([1.,2.,4.],f,held=h)
    yield verify([1.,UP],"fpareto",held=MODELS["fpareto"][0],precisions=(96,))
    yield verify([1.,UP],"fpareto",held=MODELS["fpareto"][0])
    yield verify([.25,.5],"gb2",held=dict(scale=1.,shape2=TOP),precisions=(96,))
    yield verify([2.],"nsbeta",held=dict(min=2.,max=4.))
    yield verify([1.,2.],"betapr",held=dict(scale=1.,shape1=1.),candidate={"shape2":1.})


def check_masks():
    for f,(h,a,b) in MODELS.items():
        for x in ([], [math.inf], [math.nan], [h.get("min",0.)]):
            assert verify(x,f,held=h)["outcome"]=="invalid_input"
        assert verify([1.],f,held=h)["outcome"]=="unbounded"
        assert verify([1.],f,held=dict(h,**{a:0.}))["outcome"]=="invalid_input"
        for bad in [h.keys()-{k} for k in h]:
            try:
                verify([1.,2.],f,held={k:h[k] for k in bad})
            except ValueError:
                continue
            raise AssertionError((f,bad))
        for kwargs in (dict(held=dict(h,**{a:1.,b:2.})),
                       dict(held=h,candidate={a:1.}),dict(held=dict(h,extra=1.))):
            try:
                verify([1.,2.],f,**kwargs)
            except ValueError:
                continue
            raise AssertionError((f,kwargs))
    for f in ("genbeta","nsbeta"):
        assert verify([1.,8.],f,held=MODELS[f][0])["outcome"]=="invalid_input"
    assert verify([1.,2.],"nsbeta",held=dict(min=3.,max=2.))["outcome"]=="invalid_input"


def check_extremes():
    # Equivalent presentations of two asymmetric beta samples.
    t = [.0625,.25,.5625]
    beta = verify(t,"beta")["coefficients"]
    for f,x,h in (("nsbeta",[1.,4.,9.],dict(min=0.,max=16.)),
                  ("genbeta",[1.,2.,3.],dict(scale=4.,shape3=2.))):
        fitted = verify(x,f,held=h)["coefficients"]
        for k in beta:
            assert fitted[k]["candidate"]==beta[k]["candidate"]
    for f,x,h in (("betapr",[1.,4.,9.],dict(scale=1.)),
                  ("gb2",[1.,2.,3.],dict(scale=1.,shape2=2.)),
                  ("fpareto",[-1.,0.,1.],dict(min=-2.,scale=1.,shape2=2.))):
        fitted = verify(x,f,held=h)["coefficients"]
        _,a,b = MODELS[f]
        words = (fitted[a]["candidate"], fitted[b]["candidate"])
        if f=="betapr":
            baseline = words
        else:
            assert words==baseline
    # Binary64 subtraction would make the two shifted observations equal.
    assert 1.+1.==UP+1.
    h = MODELS["fpareto"][0]
    assert verify([1.,UP],"fpareto",held=h,precisions=(96,))["decision"]=="inconclusive"
    # A single transformed double would round to exactly one.
    assert TOP/(TOP+1.)==1.
    r = verify([TOP/2,TOP],"betapr",held=dict(scale=TINY))
    assert r["decision"]=="out_of_range"
    assert r["coefficients"]["shape1"]["decision"]=="out_of_range"
    assert r["coefficients"]["shape2"]["decision"]=="certified"
    # Symmetric log odds ±d give identical shapes. Each shape times d
    # tends to 1 by the pole expansion of digamma.
    r = verify([.5,2.],"gb2",held=dict(shape2=TOP,scale=1.))
    assert r["decision"]=="certified"
    a,b = [decode(c["candidate"]) for c in r["coefficients"].values()]
    assert 0<a==b<sys.float_info.min
    with mp.workprec(224):
        d = mp.mpf(TOP)*mp.log(2)
        for cut,direction in ((cell(a).lower,1),(cell(a).upper,-1)):
            z = mp.mpf(cut.numerator)/cut.denominator
            score = mp.digamma(2*z)-mp.digamma(z)-d/2-mp.log1p(mp.exp(-d))
            assert mp.sign(score)==direction
    for f,h,k in (("genbeta",dict(shape3=TOP,scale=1.),"shape2"),
                  ("gb2",dict(shape2=TOP,scale=1.),"shape1"),
                  ("gb2",dict(shape2=TOP,scale=.125),"shape3")):
        r = verify([.25,.5],f,held=h)
        assert r["decision"]==r["coefficients"][k]["decision"]=="out_of_range"


def check():
    check_masks()
    check_extremes()
    counts = Counter()
    neighbours = 0
    for group,f,x,h,prec in cases():
        r = verify(x,f,held=h)
        assert r.get("decision")=="certified" and r["candidate_in_domain"], (x,f,h,r)
        counts[group,r["precision"]] += 1
        p = {k:decode(c["candidate"]) for k,c in r["coefficients"].items()}
        assert verify(reversed(x),f,held=h,candidate=p)["decision"]=="certified"
        _,first,second = MODELS[f]
        mapping = {first:"shape1",second:"shape2"}
        held = {mapping[k]:h[k] for k in mapping if k in h}
        assert set(p)==mapping.keys()-h.keys()
        for k,v in p.items():
            with mp.workprec(prec):
                y = [direct(t,f,h) for t in x]
                c = cell(v)
                assert reference(y,"beta",held,mapping[k],c.lower)>0, (f,x,h,k)
                assert reference(y,"beta",held,mapping[k],c.upper)<0, (f,x,h,k)
            for d in (-math.inf,math.inf):
                wrong = dict(p)
                wrong[k] = math.nextafter(v,d)
                bad = verify(x,f,held=h,candidate=wrong)
                assert bad["decision"]==bad["coefficients"][k]["decision"]=="excluded"
                neighbours += 1
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved==list(records())
    for r in saved:
        replay(r)
    print(counts,neighbours,"wrong neighbours excluded")


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
