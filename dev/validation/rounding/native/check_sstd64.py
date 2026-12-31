"""High precision controls in public mean and SD coordinates."""
from collections import Counter
import math
from pathlib import Path
import random
import subprocess
import sys
from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import cell


def cases(campaign):
    if campaign:
        rng=random.Random(90192)
        for _ in range(48):
            xs=[rng.uniform(-2,3) for _ in range(rng.randint(2,7))]
            nu=rng.uniform(30,80)
            yield 'm',nu,rng.uniform(.6,1.7),5,xs,'certified'
            yield 's',nu,rng.uniform(.96,1.04),rng.uniform(-1,1),xs,'certified'
            yield 'j',nu,rng.uniform(.6,1.7),0,xs,'certified'
        return
    for op in 'msj':
        for xs in ([],[math.nan],[math.inf]):
            yield op,10,1,2,xs,'invalid'
        for n,k in [(2,1),(math.inf,1),(10,0),(10,math.nan)]:
            yield op,n,k,2,[1,2],'invalid'
        yield op,10,1,2,[1,2]*65,'deferred'
        yield op,32,1.04,2,[1,2,3],'certified'
    yield 'm',5,2,0,[1],'invalid'
    yield 'm',5,1,1,[0,1,20],'deferred'
    yield 'm',3,1,1,[-2,2],'multiple'
    yield 'm',3,1,1,[-1,1],'certified'
    yield 'm',3,1,1,[1,math.nextafter(1.,2.)],'certified'
    yield 'm',5,1.5,3,[2],'certified'
    yield 's',3,1,0,[0,0,0,1],'unattained'
    yield 's',3,1.2,0,[0,0,0,1],'deferred'
    yield 's',3,1.2,0,[0,0,0,0,1],'unbounded'
    yield 's',5,2,0,[1,2,3],'deferred'
    yield 's',5,1,0,[0,1,2,3],'certified'
    yield 'j',5,1.25,0,[2,2],'unbounded'
    yield 'j',3,1.25,0,[1,2,3],'deferred'
    yield 'j',3,1.25,0,[1,2],'certified'
    yield 'j',8,.5,0,[1,math.nextafter(1.,2.)],'certified'
    yield 'j',10,1.5,0,[-1.,2.,5.],'certified'


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def check(row,words):
    op,nu,k,h,x,status=row
    if not words:
        return
    v,k,h=map(mp.mpf,(nu,k,h))
    x=list(map(mp.mpf,x))
    if status=='multiple':
        targets=[-mp.sqrt(3),mp.sqrt(3)]
    elif op=='m' and k==1 and len(x)==2:
        targets=[sum(x)/2]
    else:
        shift=mp.gamma((v-1)/2)/mp.gamma(v/2)*mp.sqrt((v-2)/mp.pi)*(k-1/k)
        scale=mp.sqrt(k*k+k**-2-1-shift*shift)
        def loglike(mu,sd):
            z=[(y-mu)*scale/sd+shift for y in x]
            return -len(x)*mp.log(sd)-(v+1)/2*mp.fsum(
                mp.log1p((t/k if t>0 else t*k)**2/(v-2)) for t in z)
        if op=='j':
            def scores(m,s):
                return mp.diff(lambda u:loglike(u,s),m),mp.diff(lambda u:loglike(m,u),s)
            a=min(x)
            b=max(x)-a
            x=[(y-a)/b for y in x]
            start=(mp.mpf(".5"),mp.mpf(".5")) if b<1e-12 else ((words[0]-a)/b,words[1]/b)
            m,s=mp.findroot(scores,start,tol=mp.mpf(2)**-180)
            targets=[a+b*m,b*s]
        else:
            f=(lambda u:loglike(u,h)) if op=='m' else (lambda u:loglike(h,u))
            box=cell(words[0])
            assert box.compare(mp.diff(f,real(box.lower)),mp.diff(f,real(box.upper)))
            return
    for t,w in zip(targets,words,strict=True):
        box=cell(w)
        assert box.compare(t-real(box.lower), t-real(box.upper))


if __name__=='__main__':
    mp.prec=384
    rows=list(cases('--campaign' in sys.argv))
    lines=[' '.join([op,*[float(t).hex() for t in [v,k,h,*x]]]) for op,v,k,h,x,_ in rows]
    answers=subprocess.check_output([sys.argv[1]],input='\n'.join(lines)+'\n',text=True).splitlines()
    stats=Counter()
    for row,line in zip(rows,answers,strict=True):
        status,domain,*raw=line.split()
        assert status==row[-1],(row,line)
        assert len(raw)==((2 if row[0]=='j' else 1) if status=='certified' else 2 if status=='multiple' else 0)
        assert int(domain)==bool(raw)
        check(row,list(map(float.fromhex,raw)))
        stats[status]+=1
    print(len(rows),stats)
