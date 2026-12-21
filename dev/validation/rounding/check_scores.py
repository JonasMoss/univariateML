"""Independent high-precision comparisons at public binary64 cell boundaries."""
import json
import math
import random
from collections import Counter
from pathlib import Path

import mpmath as mp

from transformed import replay, verify
from verifier import OVERFLOW, bits, cell, decode

FIXTURES = Path(__file__).with_name("scores.jsonl")
TINY = math.ulp(0.)
ADJ = [.5, math.nextafter(.5,1.)]
# Adjacent integers on opposite sides of a public rounding cut.
Z = 3511013249381976633568610802
L = 15882339852027695


def invpsi(y):
    """Independent Newton inversion of the strictly increasing digamma."""
    b = mp.exp(y)+mp.mpf(".5") if y>=-2 else -1/(y+mp.euler)
    for _ in range(32):
        d = (mp.digamma(b)-y)/mp.polygamma(1,b)
        if abs(d)<mp.sqrt(mp.eps)*b:
            return b-d
        b = max(b/2,b-d)
    raise ArithmeticError("inverse digamma stalled")


def reference(sample,f,h,key,cut):
    """Scalar sign comparison, including a one-dimensional reduction of joint beta."""
    a = mp.mpf(cut.numerator)/cut.denominator
    n = len(sample)
    if f=="lgser":
        if a>=1:
            return -1
        if a<=0:
            return 1
        # Model mean written on the negative log-complement scale.
        t = -mp.log1p(-a)
        return mp.sign(sum(sample)*t-n*mp.expm1(t))
    if f=="zeta":
        if a<=1:
            return 1
        m = -mp.zeta(a,derivative=1)/mp.zeta(a)
        return mp.sign(n*m-mp.fsum(map(mp.log,sample)))
    if a<=0:
        return 1
    data = list(map(mp.mpf,sample))
    u = -mp.fsum(map(mp.log,data))/n
    v = -mp.fsum(mp.log1p(-z) for z in data)/n
    if key=="shape2":
        u,v = v,u
    if h:
        b = mp.mpf(next(iter(h.values())))
    else:
        b = invpsi(mp.digamma(a)+u-v)
    return mp.sign(mp.digamma(a+b)-mp.digamma(a)-u)


def cases():
    rng = random.Random(9026)
    for n in (2,7,32,100):
        for _ in range(6):
            x = [rng.uniform(.01,.99) for _ in range(n)]
            for h in ({},{"shape1":1.25},{"shape2":.625}):
                yield "ordinary",x,"beta",h,224
            y = [rng.randrange(1,40) for _ in range(n)]
            for f in ("lgser","zeta"):
                yield "ordinary",y,f,{},224
    for x in (ADJ,[.25,.75],[.5]*999+[TINY],[TINY,math.nextafter(1.,0.)]):
        yield "edge",x,"beta",{},512
    for h in ({"shape1":1.},{"shape2":2.}):
        yield "edge",[.25],"beta",h,224
    yield "edge",[TINY,2*TINY],"beta",{},1536
    for f in ("lgser","zeta"):
        for x in ([1]*999+[2],[2**50000+1]):
            yield "edge",x,f,{},256
    for i in (0,1):
        yield "edge",[Z+i],"zeta",{},256
        yield "edge",[1]*32+[L+i],"lgser",{},256


def records():
    for h in ({},{"shape1":1.25},{"shape2":.625}):
        yield verify([.25,.75],"beta",held=h)
    yield verify(ADJ,"beta",precisions=(96,))
    yield verify([.5,.5],"beta")
    for f in ("lgser","zeta"):
        yield verify([1,1],f)
    for i in (0,1):
        yield verify([Z+i],"zeta")
        yield verify([1]*32+[L+i],"lgser")
    yield verify([1,2],"zeta",candidate={"s":1.})


def check():
    counts = Counter()
    neighbours = 0
    for group,x,f,h,precision in cases():
        r = verify(x,f,held=h)
        assert r["outcome"]=="singleton",r
        counts[group,f,r["decision"],r["precision"]] += 1
        if r["decision"]=="out_of_range":
            assert x==[TINY,2*TINY]
            assert r["coefficients"]["shape2"]["decision"]=="out_of_range"
            with mp.workprec(precision):
                assert reference(x,f,h,"shape2",OVERFLOW)>0
                c = cell(decode(r["coefficients"]["shape1"]["candidate"]))
                assert reference(x,f,h,"shape1",c.lower)>0
                assert reference(x,f,h,"shape1",c.upper)<0
            continue
        assert r["decision"]=="certified", r
        p = {k:decode(c["candidate"]) for k,c in r["coefficients"].items()}
        assert verify(reversed(x),f,held=h,candidate=p)["decision"]=="certified"
        for k,v in p.items():
            c = cell(v)
            with mp.workprec(precision):
                assert reference(x,f,h,k,c.lower)>0, (f,x,h,k,v)
                assert reference(x,f,h,k,c.upper)<0, (f,x,h,k,v)
            for d in (-math.inf,math.inf):
                wrong = dict(p)
                wrong[k] = math.nextafter(v,d)
                result = verify(x,f,held=h,candidate=wrong)
                assert result["decision"]==result["coefficients"][k]["decision"]=="excluded"
                neighbours += 1
    for f in ("lgser","zeta"):
        for x in ([],[0,1],[-1],[1.5],[math.nan],[math.inf]):
            assert verify(x,f)["outcome"]=="invalid_input"
        assert verify([1,1.],f)["outcome"]=="unattained"
        assert verify([1.,2.],f)["coefficients"]==verify([1,2],f)["coefficients"]
    for f,x,key in (("lgser",[1]*32+[L],"theta"),("zeta",[Z],"s")):
        assert float(x[-1])==float(x[-1]+1)
        left = verify(x,f)
        right = verify(x[:-1]+[x[-1]+1],f)
        assert left["coefficients"][key]["candidate"]!=right["coefficients"][key]["candidate"]
        if f=="lgser":
            assert left["candidate_in_domain"] and not right["candidate_in_domain"]
            assert right["coefficients"][key]["candidate"]==bits(1.)
    assert verify([.5],"beta")["outcome"]=="unbounded"
    for x in ([0.,.2],[1.],[math.inf]):
        assert verify(x,"beta")["outcome"]=="invalid_input"
    assert verify([.5],"beta",held={"shape1":0.})["outcome"]=="invalid_input"
    assert verify(ADJ,"beta",precisions=(96,))["decision"]=="inconclusive"
    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved==list(records())
    for r in saved:
        replay(r)
    print(counts, neighbours, "wrong neighbours excluded")


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
