"""Check rounding cuts with fractions, mpmath Bessel functions and slash scores."""
from collections import Counter
from fractions import Fraction as Q
from pathlib import Path
import math
import random
import subprocess
import sys
from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import cell, OVERFLOW

T,H=math.ulp(0.),sys.float_info.max


def cases(campaign):
    if campaign:
        rng=random.Random(90762)
        for _ in range(20):
            x=[rng.uniform(-3,3) for _ in range(4)]
            d=rng.uniform(.5,2)
            m=rng.uniform(-1,1)
            yield 'a',rng.uniform(-1,1),d,m,x
            yield 'b',rng.uniform(.25,2),d,m,x
            yield 'n',0,d,m,x
        for _ in range(48):
            x=[rng.uniform(-2,2) for _ in range(6)]
            yield 'm',4,0,0,x
            yield 's',rng.uniform(-2,2),0,0,x
            yield 'j',0,0,0,[min(x),max(x)]*3
        return
    for op in 'abnsmj':
        for xs in [[],[math.inf],[0],[1],[1,2],[-1,1],[-1,0,1],[0,0,1],[0,1,1]]:
            yield op,1,1,0,xs
    for op in 'abn':
        for d,m in [(0,1),(1,math.nan),(math.inf,1)]:
            yield op,1,d,m,[1,2]
    for op in 'an':
        yield op,0,1,0,[1,-1]*33
        yield op,0,1,0,[1,math.nextafter(1.,2.)]
    for a,d,x in [(0,1,1),(-1,1,1),(1,1,H),(T,1,-1),(H,T,-H),(H,H,1)]:
        yield 'b',a,d,0,[x]
    for op in 'msj':
        for xs in [[0,T],[1,math.nextafter(1.,2.)],[-1,1]*65]:
            yield op,1,0,0,xs
    yield 's',0,0,0,[T]
    yield 's',-H,0,0,[H]
    yield 'm',0,0,0,[1]
    yield 'm',1,0,0,[-1,0,1]
    yield 'm',2,0,0,[-1,0,1]
    yield 'm',1,0,0,[-T,0]


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def cuts(w,score):
    c=cell(w)
    assert c.compare(score(c.lower),score(c.upper)),w


def nig(op,a,d,m,x,words,domain):
    if d<=0 or (op=='b' and a<=0):
        return 'invalid'
    y=[v-m for v in x]
    n=len(x)
    total=sum(y)
    if op=='b':
        w,=words
        assert domain==(abs(w)<a)
        def sign(t):
            if total*t<=0:
                return total-t
            diff=(a*total)**2-t*t*((n*d)**2+total**2)
            return diff if total>0 else -diff
        cuts(w,sign)
        return 'certified'
    if (op=='n' and min(x)==max(x)) or (op=='a' and not any(y)):
        return 'unbounded'
    if n>64:
        return 'deferred'
    radii=[mp.sqrt(real(d*d+z*z)) for z in y]
    R=mp.sqrt(real((n*d)**2+total**2))
    def score(u):
        if op=='a' and u<=real(abs(a)):
            return 1
        lead=R if op=='n' else n*real(d)*u/mp.sqrt(u*u-real(a*a))
        # K1' = -(K0+K2)/2, keeping the log(alpha) term separately.
        return lead+n/u-mp.fsum(r*(mp.besselk(0,r*u)+mp.besselk(2,r*u))/
                                 (2*mp.besselk(1,r*u)) for r in radii)
    cuts(words[0],lambda c:score(real(c)))
    if op=='n':
        def tilt(t):
            if total*t<=0:
                return total-t
            return mp.sign(real(total))*score(real(t/total)*R)
        cuts(words[1],tilt)
    assert domain==(words[0]>abs(a if op=='a' else words[1]))
    return 'certified'


def slash(op,a,x,words,domain,status):
    l,h,n=min(x),max(x),len(x)
    if op=='m' and a<=0:
        return 'invalid'
    if op=='s':
        k=x.count(a)
        if 2*k>=n:
            return 'unbounded' if 2*k>n else 'unattained'
    if op=='j' and 2*max(x.count(l),x.count(h))>n:
        return 'unbounded'
    if n>128:
        return 'deferred'
    if op=='j':
        if len(set(x))!=2:
            return 'deferred'
        a=(l+h)/2
        assert cell(words[0]).decide(a,a)=='certified'
    if op=='m':
        if h-l>a:
            return 'deferred'
        assert domain
        if sorted(x)==sorted(l+h-v for v in x):
            mid=(l+h)/2
            assert cell(words[0]).decide(mid,mid)=='certified'
        else:
            def location(c):
                def term(v):
                    z=real((v-c)/a)
                    if not z:
                        return 0
                    return 2/z-z/mp.expm1(z*z/2)
                return mp.fsum(map(term,x))
            cuts(words[0],location)
        return 'certified'
    def scale(c):
        if c<=0:
            return 1
        def term(v):
            z=real((v-a)/c)
            return 1-z*z/mp.expm1(z*z/2) if z else -1
        return mp.fsum(map(term,x))
    if status=='overflow':
        assert scale(OVERFLOW)>0
        return status
    assert domain==(words[-1]>0)
    cuts(words[-1],scale)
    return 'certified'


if __name__=='__main__':
    mp.prec=224
    rows=list(cases('--campaign' in sys.argv))
    data=[' '.join([op,*[float(t).hex() for t in (a,d,m,*x)]]) for op,a,d,m,x in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(data)+'\n',text=True).splitlines()
    stats=Counter()
    for row,line in zip(rows,lines,strict=True):
        op,a,d,m,x=row
        status,flag,*raw=line.split()
        words=list(map(float.fromhex,raw))
        assert bool(words)==(status=='certified') and (words or flag=='0')
        try:
            if not x or not all(map(math.isfinite,[a,d,m,*x])):
                expected='invalid'
            elif op in 'abn':
                expected=nig(op,Q(a),Q(d),Q(m),list(map(Q,x)),words,int(flag))
            else:
                expected=slash(op,Q(a),list(map(Q,x)),words,int(flag),status)
            assert status==expected, expected
        except Exception:
            print(row,line)
            raise
        stats[op,status]+=1
    print(len(rows),stats)
