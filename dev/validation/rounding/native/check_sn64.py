"""Compare Azzalini skew-normal fits with rational and high-precision controls."""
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

T,H = math.ulp(0.),sys.float_info.max


def cases(campaign):
    if campaign:
        rng = random.Random(90615)
        for _ in range(40):
            x = [-rng.uniform(.1, 3), rng.uniform(.1,3)]
            x += [rng.uniform(-3,3) for _ in range(rng.randint(1,5))]
            s,a = rng.uniform(.25,3), rng.uniform(-6,6)
            yield 'x',s,a,x
            yield 'w',.125,a,x
            yield 'a',0,s,x
            yield 'X',0,0,x
            yield 'A',a,0,x
        return
    for op in 'xwaXA':
        for x in ([],[math.nan],[0],[0,1],[0,-1],[-1,1],[-2,1,3],[1]*128+[2]):
            yield op, int(op=='x'), 1, x
        yield op, math.inf, 1, [0]
    yield 'x',0,1,[1]
    yield 'a',0,-1,[1]
    yield 'x',1,0,[1,math.nextafter(1.,2.)]
    yield 'x',1,0,[T,0]
    yield 'x',1,0,[-T,0]
    yield 'w',0,0,[T,0,0,0]
    yield 'w',-H,0,[H]
    yield 'A',0,0,[-H,H]
    yield 'A',0,0,[1,math.nextafter(1.,2.)]
    yield 'A',0,0,[T,0]
    yield 'X',0,0,[-T,T]
    yield 'X',0,0,[-2*T,T]
    yield 'a',0,H,[-.125,1,1]


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def check(row,words,domain):
    op,h,k,data=row
    if not data or not all(map(math.isfinite,[h,k,*data])) or (
            op=='x' and h<=0) or (op=='a' and k<=0):
        return 'invalid'
    if len(data)>128:
        return 'deferred'
    lo,hi=min(data),max(data)
    if (op=='A' and lo==hi) or (op in 'Xw' and lo==hi==h):
        return 'unbounded'
    if op in 'aX':
        if lo==hi==h:
            return 'multiple'
        if lo>=h or hi<=h:
            return 'unattained'
    n=len(data)
    x=list(map(mp.mpf,data))
    hq=Q(h)
    h,k=mp.mpf(h),mp.mpf(k)
    if op=='A':
        hq=sum(map(Q,data))/n
    var=sum((Q(y)-hq)**2 for y in data)/n

    def inside(w,t):
        box=cell(w)
        assert box.compare(t-real(box.lower),t-real(box.upper))

    if op=='A' and h:
        m,s=words
        def system(u,v):
            z=[(y-u)/v for y in x]
            g=[t-h*mp.npdf(h*t)/mp.ncdf(h*t) for t in z]
            return mp.fsum(g),mp.fdot(z,g)-n
        u,v=mp.findroot(system,(mp.mpf(m),mp.mpf(s)),tol=mp.mpf(2)**-180)
        inside(m,u)
        inside(s,v)
        assert domain==(s>0)
        return 'certified'
    if op=='x' and not k or op=='A':
        mean=sum(map(Q,data))/n
        assert cell(words[0]).decide(mean,mean)=='certified'
        if op=='x':
            assert domain
            return 'certified'
    if op in 'AX' or (op=='w' and not k):
        if var>=OVERFLOW**2:
            return 'overflow'
        s=words[op=='A']
        box=cell(s)
        assert box.compare(var-box.lower**2,var-box.upper**2)
        assert domain==(s>0)
        if op!='X':
            return 'certified'
        k=mp.sqrt(real(var))
    else:
        assert domain==(bool(words) and (op!='w' or words[0]>0))

    def score(c):
        if op=='w' and c<=0:
            return 1
        if op in 'aX' and not c:
            return sum(Q(y)-hq for y in data)
        def likelihood(f):
            m,s,a=(f,h,k) if op=='x' else (h,f,k) if op=='w' else (h,k,f)
            z=[(y-m)/s for y in x]
            return -n*mp.log(s)+mp.fsum(mp.log(mp.ncdf(a*t))-t*t/2 for t in z)
        if op in 'aX':
            # Differentiate on the standardized slope scale for subnormal s.
            return mp.diff(lambda b: likelihood(b*k),real(c)/k)
        return mp.diff(likelihood,real(c))
    if not words:
        assert score(OVERFLOW)>0
        return 'overflow'
    box=cell(words[-1])
    assert box.compare(score(box.lower),score(box.upper))
    return 'certified'


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    lines=[' '.join([op,*[float(v).hex() for v in [a,b,*xs]]]) for op,a,b,xs in rows]
    output=subprocess.check_output([sys.argv[1]],input='\n'.join(lines)+'\n',text=True)
    counts=Counter()
    for row,line in zip(rows,output.splitlines(),strict=True):
        status,flag,*raw=line.split()
        assert bool(raw)==(status=='certified') and (raw or flag=='0')
        try:
            assert check(row,list(map(float.fromhex,raw)),bool(int(flag)))==status
        except Exception:
            print(row,line)
            raise
        counts[status]+=1
    print(len(rows),counts)
