"""Tukey lambda. Verify each cut by rational partial fractions."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from verifier import cell, OVERFLOW

H,T=sys.float_info.max,math.ulp(0.)


def cases(campaign):
    if campaign:
        rng=random.Random(900133)
        for _ in range(32):
            d=2.**rng.choice([-1074,-620,0,510,1016])
            xs=[rng.randint(-8,8)*d for _ in range(rng.randint(2,6))]+[d]
            for k in [.5,rng.choice([1,2])]:
                yield None,18*d,k,xs
                yield 0,None,k,xs
                yield None,None,k,xs+[-x for x in xs]
            yield None,None,None,[-d,d]*3
            yield 0,None,None,[-d,d,d]
            yield None,9*d,None,xs
            yield 0,9*d,None,xs
        return
    for k in [None,.5,1,2]:
        for x in [[],[1],[1,2],[1,1,2],[1,2,3],[0,T],[-H,H],
                  [1,math.nextafter(1.,2.)],[math.nan]]:
            yield None,None,k,x
        for x in [[1],[0],[1,2],[0,T],[-1,1],[-1,2]]:
            yield None,1,k,x
            yield 0,None,k,x
    yield 0,1,None,[-1,1]
    yield 0,1,None,[1,2]
    yield 0,1,1,[1]
    yield None,0,None,[0]
    yield math.nan,None,1,[1]
    yield None,None,math.inf,[0,1]
    yield None,None,.25,[1,2]
    yield None,H,1,[H]
    yield None,T,2,[0]
    yield None,None,.5,[1,2]*17
    yield None,1,.5,[0,1,3]
    yield None,1,.5,[-2,2]
    yield 5,None,.5,[-1,-2,3]


def check(row,words,domain):
    mu,sigma,k,xs=row
    if (not xs or None not in row[:3] or
        any(not math.isfinite(v) for v in [mu,sigma,k,*xs] if v is not None)
        or (sigma is not None and sigma<=0)):
        return 'invalid'
    x=sorted(map(Q,xs))
    l,r=x[0],x[-1]
    center=(l+r)/2 if mu is None else Q(mu)
    radius=max(abs(y-center) for y in x)
    if sigma is None and not radius:
        return 'unbounded'
    if k==.5:
        if len(x)>32:
            return 'deferred'
        if sigma is not None and radius>=2*Q(sigma):
            return 'invalid'
        if sigma is None and mu is None:
            if [l+r-y for y in reversed(x)]!=x:
                return 'deferred'
            if abs(center)>=OVERFLOW:
                return 'overflow'
            assert cell(words[0]).decide(center,center)=='certified'
        def score(c):
            a,s=(c,Q(sigma)) if sigma is not None else (center,c)
            if s<=0 or a+2*s<=r:
                return 1
            if a-2*s>=l:
                return -1 if sigma is not None else 1
            def term(t):
                v=2*t/(1-t*t)-t/(2-t*t)
                return v if sigma is not None else t*v-1
            return sum(term((y-a)/(2*s)) for y in x)
        if score(OVERFLOW)>=0 or (sigma is not None and score(-OVERFLOW)<=0):
            return 'overflow'
        assert len(words)==(2 if sigma is None and mu is None else 1)
        c=cell(words[-1])
        assert c.compare(score(c.lower),score(c.upper))
        m=Q(words[0]) if mu is None else center
        b=Q(sigma if sigma is not None else words[-1])
        assert domain==(max(abs(y-m) for y in x)<2*b)
        return 'certified'
    if k not in (None,1,2):
        return 'deferred'
    if k is None and sigma is None:
        if mu is not None and center in x:
            return 'unbounded'
        if mu is None and len(set(x))==2 and x.count(l)!=x.count(r):
            return 'unbounded'
        if any(abs(y-center)!=radius for y in x):
            return 'deferred'
    shape=Q(1 if k is None else k)
    sd=radius*shape if sigma is None else Q(sigma)
    if sd<radius*shape:
        return 'deferred' if k is None else 'invalid'
    means=[] if mu is not None else sorted({r-sd/shape,l+sd/shape})
    targets=means+([sd] if sigma is None else [])+([shape] if k is None else [])
    if any(abs(t)>=OVERFLOW for t in targets):
        return 'overflow'
    for w,t in zip(words,targets,strict=True):
        assert cell(w).decide(t,t)=='certified'
    s=Q(words[len(means)]) if sigma is None else sd
    assert domain==(s>0 and all(abs(y-Q(m))*shape<=s for m in words[:len(means)] or [mu] for y in x))
    return 'multiple' if len(means)>1 else 'certified'


if __name__=='__main__':
    rows=list(cases('--campaign' in sys.argv))
    requests=[' '.join('*' if v is None else float(v).hex() for v in [a,b,c,*xs]) for a,b,c,xs in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(requests)+'\n',text=True).splitlines()
    counts=Counter()
    for row,line in zip(rows,lines,strict=True):
        status,d,*w=line.split()
        assert bool(w)==(status in ('certified','multiple'))
        try:
            assert check(row,list(map(float.fromhex,w)),int(d))==status
        except Exception:
            print(row,line)
            raise
        counts[status]+=1
    print(len(rows),counts)
