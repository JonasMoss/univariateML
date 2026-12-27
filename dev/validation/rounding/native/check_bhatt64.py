"""Bhattacharjee checks by rational moments and differentiated log probabilities."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import cell, OVERFLOW

T,H=math.ulp(0.),sys.float_info.max


def cases(campaign):
    if campaign:
        rng=random.Random(90198)
        for _ in range(40):
            x=[-1.,1.]+[rng.uniform(-1,1) for _ in range(rng.randrange(1,7))]
            a=rng.uniform(.01,.75)
            m=rng.uniform(-.2,.2)
            yield 'm',rng.uniform(.4,2),a,x
            yield 's',m,a,x
            yield 'j',0,a,x
            yield 'a',m,1.25,x
            yield 'w',0,1,x
        return
    for op in 'msjaw':
        for xs in [[],[math.inf],[1]*129,[0],[0,1,2],[-2,1,3]]:
            yield op,1,1,xs
        yield op,1,-1,[1,2]
    for op in 'msj':
        for xs in [[0,1],[0,0],[1,math.nextafter(1.,2.)],[-H,H],[T,2*T]]:
            yield op,1,0,xs
    yield 'm',1,.5,[-T,0]
    yield 'm',1,2,[1,math.nextafter(1.,2.)]
    yield 'm',0,1,[1]
    yield 's',0,.5,[-1,1]
    yield 's',0,1,[-1,1]
    yield 's',0,1,[0,1]
    yield 'j',0,.5,[-1,1]
    yield 'j',0,1,[-1,0,1]
    yield 'j',0,1,[0,1,4,5]
    yield 's',-H,0,[H]
    for op in 'aw':
        yield op,0,0,[1]
        yield op,0,1,[-1,1]
        yield op,0,1,[-1,math.nextafter(1.,2.)]


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def check(row,words,domain):
    op,h,k,data=row
    if not data or not all(map(math.isfinite,data)) or k<0 or (op in 'aw' and not k) or (op=='m' and h<=0):
        return 'invalid'
    if len(data)>128:
        return 'deferred'
    x=list(map(Q,data))
    n=len(x)
    avg=sum(x)/n
    def exact(w,q):
        assert cell(w).decide(q,q)=='certified'
    if op in 'aw':
        center=Q(h) if op=='a' else avg
        if sum((v-center)**2 for v in x)>n*Q(k)**2:
            return 'deferred'
        if op=='w':
            exact(words.pop(0),avg)
        assert words==[0.] and domain
        return 'certified'
    if op in 'js':
        radius=(max(x)-min(x))/2 if op=='j' else max(abs(v-Q(h)) for v in x)
        if radius<=k:
            return 'unattained' if k else 'unbounded'
        if k==0:
            center=avg if op=='j' else Q(h)
            var=sum((v-center)**2 for v in x)/n
            if var>=OVERFLOW**2:
                return 'overflow'
            if op=='j':
                exact(words.pop(0),avg)
            w,=words
            c=cell(w)
            assert c.compare(var-c.lower**2,var-c.upper**2) and domain==(w>0)
            return 'certified'
    if op=='m' and (not k or sorted(x)==sorted(2*avg-v for v in x)):
        exact(words[0],avg)
        assert domain
        return 'certified'

    def loglike(m,s):
        return mp.fsum(mp.log(mp.erf((v-m+k)/(s*mp.sqrt(2)))-
                              mp.erf((v-m-k)/(s*mp.sqrt(2)))) for v in data)
    assert domain
    if op=='j':
        def scores(m,s):
            return mp.diff(lambda u:loglike(u,s),m),mp.diff(lambda v:loglike(m,v),s)
        targets=mp.findroot(scores,tuple(map(mp.mpf,words)),tol=mp.mpf(2)**-190)
        for t,w in zip(targets,words,strict=True):
            if not w and not avg and sorted(x)==sorted(-v for v in x):
                exact(w,avg)
                continue
            c=cell(w)
            assert real(c.lower)<t<real(c.upper)
    else:
        def slope(q):
            target=(lambda u:loglike(u,mp.mpf(h))) if op=='m' else (lambda v:loglike(mp.mpf(h),v))
            return mp.diff(target,real(q))
        w,=words
        c=cell(w)
        assert c.compare(slope(c.lower),slope(c.upper))
    return 'certified'


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    lines=[' '.join([op,*[float(t).hex() for t in (h,k,*x)]]) for op,h,k,x in rows]
    out=subprocess.check_output([sys.argv[1]],input='\n'.join(lines)+'\n',text=True).splitlines()
    counts=Counter()
    for row,line in zip(rows,out,strict=True):
        status,d,*raw=line.split()
        assert bool(raw)==(status=='certified')
        try:
            assert check(row,list(map(float.fromhex,raw)),int(d))==status
        except Exception:
            print(row,line)
            raise
        counts[status]+=1
    print(len(rows),counts)
