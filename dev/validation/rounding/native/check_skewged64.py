"""Check public coefficients by high-precision loss minimization and SD scores."""
from collections import Counter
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
        rng=random.Random(90941)
        for _ in range(40):
            data=[rng.uniform(-5,5) for _ in range(rng.randint(2,9))]
            for p in ('N',rng.choice([1.25,1.5,2.5,3.,4.])):
                k=2**rng.uniform(-2.,2.)
                for op in 'jms':
                    yield op,p,k,rng.uniform(.125,3.),data
        return
    for p in ('N',1.,1.5,.5):
        for op in 'jms':
            for x in [[],[math.inf],[2],[1],[1,2,3],[-1,0,1,2]]:
                yield op,p,2,1,x
    for op in 'jm':
        for k in (.5,2.):
            yield op,1,k,1,[1,2,3,4,5]
            yield op,1,k,1,[1,1,1,1,1,2,3,4,5,6]
    for p in ('N',3):
        for op in 'jms':
            yield op,p,1.5,1,[1,math.nextafter(1.,2.)]
            yield op,p,2,0,[T,2*T]
            yield op,p,0,1,[1,2]
        yield 'm',p,2,H,[H]
        yield 'j',p,2,0,[1,2]*65
    yield 'j',0,2,1,[1,2]
    yield 'j','N',1,1,[1,2,3]


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def check(row,status,domain,interval,words):
    op,p,k,h,xs=row
    p=2 if p=='N' else p
    if not xs or not all(map(math.isfinite,xs)) or min(k,p)<=0 or (op=='m' and h<=0):
        return 'invalid'
    if min(xs)==max(xs) and (op=='j' or (op=='s' and h==xs[0])):
        return 'unbounded'
    if len(xs)>128 or (op=='s' and p<1):
        return 'deferred'
    p,k,h=map(mp.mpf,(p,k,h))
    x=sorted(map(mp.mpf,xs))
    n=len(x)
    K=mp.sqrt(mp.gamma(3/p)/mp.gamma(1/p))
    A=mp.gamma(2/p)/mp.sqrt(mp.gamma(1/p)*mp.gamma(3/p))
    offset=A*(k-1/k)
    D=mp.sqrt((1-A*A)*(k*k+1/k**2)+2*A*A-1)
    def residual(v):
        return v/k if v>0 else v*k
    if op=='s':
        w,=words
        assert domain==(w>0)
        def sign(c):
            if c<=0:
                return 1
            def loglik(logsd):
                return -n*logsd-mp.fsum(abs(K*residual(D*(y-h)*mp.exp(-logsd)+offset))**p for y in x)
            return mp.diff(loglik,mp.log(real(c)))
        box=cell(w)
        assert box.compare(sign(box.lower),sign(box.upper))
        return 'certified'

    def loss(a):
        return mp.fsum(abs(residual(y-a))**p for y in x)
    if p<=1:
        values={y:loss(y) for y in x}
        winners=[y for y in values if mp.almosteq(values[y],min(values.values()))]
        modes=sorted(set([min(winners),max(winners)]))
    else:
        lo,hi=x[0],x[-1]
        for _ in range(175):
            m=(lo+hi)/2
            slope=mp.fsum(k**p*(m-y)**(p-1) if y<m else -((y-m)**(p-1))/k**p for y in x)
            if slope>0:
                hi=m
            else:
                lo=m
        modes=[(lo+hi)/2]
    sd=h
    if op=='j':
        # Differentiate the dossier density with the raw mode fixed.
        # Keep the original GED normalization independent of the C++ scale map.
        lam=mp.sqrt(mp.power(2,-2/p)*mp.gamma(1/p)/mp.gamma(3/p))
        def profile(logsd):
            return -n*logsd-mp.fsum((abs(residual(y-modes[0]))*D/
                                      (lam*mp.exp(logsd)))**p/2 for y in x)
        logsd=mp.log(words[-1]) if words[-1]>0 else mp.log(T)-1
        sd=mp.exp(mp.findroot(lambda u:mp.diff(profile,u),logsd,solver='newton'))
        if p==1 and k==2 and xs==[1,2,3,4,5]:
            assert words==[2.5,3.5,math.sqrt(17)/2]
    targets=[y+offset*sd/D for y in modes]
    if op=='j':
        targets.append(sd)
    if any(abs(t)>=real(OVERFLOW) for t in targets):
        return 'overflow'
    assert interval==(len(modes)>1)
    assert domain==(op=='m' or words[-1]>0)
    for w,t in zip(words,targets,strict=True):
        box=cell(w)
        assert box.compare(t-real(box.lower),t-real(box.upper)),(t,w)
    return 'multiple' if interval else 'certified'


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    lines=[' '.join([op,str(p),*[float(t).hex() for t in (k,h,*x)]]) for op,p,k,h,x in rows]
    out=subprocess.check_output([sys.argv[1]],input='\n'.join(lines)+'\n',text=True).splitlines()
    counts=Counter()
    for row,line in zip(rows,out,strict=True):
        status,d,i,*raw=line.split()
        assert bool(raw)==(status in ('certified','multiple'))
        try:
            assert check(row,status,int(d),int(i),list(map(float.fromhex,raw)))==status
        except Exception:
            print(row,line)
            raise
        counts[status]+=1
    print(len(rows),counts)
