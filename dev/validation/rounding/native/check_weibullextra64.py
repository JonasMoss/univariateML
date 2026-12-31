"""Check rounding cells by differentiating log densities or solving both scores."""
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

T, H = math.ulp(0.), sys.float_info.max


def cases(campaign):
    rng = random.Random(90417)
    for law in 'ep':
        if campaign:
            for _ in range(32):
                xs = [2**rng.uniform(-3,3) for _ in range(rng.randint(2,8))]
                a,b,c = [2**rng.uniform(-2,2) for _ in range(3)]
                for op,h,k in [('a',b,c),('b',a,c),('c',a,b),('j',1,c)]:
                    yield law, op, h, k, xs
            continue
        for op in 'abcj':
            for xs in [[], [0], [-1], [math.nan], [1,2]*65, [1], [1,2,3], [.25,2,10]]:
                yield law, op, 1, 2, xs
            yield law, op, 1, math.inf, [2]
            yield law, op, 1, 0, [2]
        for x in [1., math.nextafter(1.,2.), T]:
            yield law,'a',1,1,[x,math.nextafter(x,2.)]
        yield law,'j',1,1,[1,math.nextafter(1.,2.)]
        yield law,'j',1,.5,[2.**-900,2.**900]
        yield law,'b',1,.5,[math.nextafter(1.,2.)]
        yield law,'a',1,2,[T]
        yield law,'a',1,2,[H]
    if campaign:
        return
    yield 'e','c',1,1,[1025]
    yield 'p','c',1,1,[T]


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def check(row,status,words):
    law,op,h,k,data = row
    if not data or not all(v>0 and math.isfinite(v) for v in [h,k,*data]):
        return 'invalid'
    if len(data)>128:
        return 'deferred'
    if min(data)==max(data) and (op=='j' or (op=='b' and h==data[0])):
        return 'unbounded'
    if op=='a' and h==k==1:
        mean=sum(map(Q,data))/len(data)
        assert cell(words[0]).decide(mean,mean)=='certified'
        return 'certified'
    x=list(map(mp.mpf,data))
    h,k=mp.mpf(h),mp.mpf(k)
    if op=='j':
        # Solve in log ratios relative to the sample minimum. Scale log
        # differences by the range to condition nearly equal samples.
        a,b=words
        anchor=min(x)
        span=mp.log(max(x)/anchor)
        y=[mp.log(v/anchor)/span for v in x]
        def equations(u,v):
            def slope(z):
                t=mp.exp(z)
                if law=='e':
                    return 1-t+(k-1)*t/mp.expm1(t)
                return 1+(k-1)*t/(1+t)-k*t*(1+t)**(k-1)
            g=[slope(u+v*t) for t in y]
            return mp.fsum(g),len(x)/v+mp.fdot(y,g)
        u,v=mp.findroot(equations,(mp.mpf(b)*mp.log(anchor/a),mp.mpf(b)*span),
                        tol=mp.mpf(2)**-200,maxsteps=25)
        for w,t in zip(words,[anchor*mp.exp(-u*span/v),v/span]):
            box=cell(w)
            assert real(box.lower)<t<real(box.upper)
        return 'certified'

    def score(cut):
        if cut<=0:
            return 1
        def likelihood(logfree):
            f=mp.exp(logfree)
            a,b,c={'a':(f,h,k),'b':(h,f,k),'c':(h,k,f)}[op]
            def term(y):
                z=b*mp.log(y/a)
                t=mp.exp(z)
                if law=='e':
                    return z-t+(c-1)*mp.log(-mp.expm1(-t))
                return z+(c-1)*mp.log1p(t)-mp.expm1(c*mp.log1p(t))
            return len(x)*mp.log(b*c)+mp.fsum(term(y) for y in x)
        return mp.diff(likelihood,mp.log(real(cut)))
    if status=='overflow':
        assert score(OVERFLOW)>0
        return status
    w,=words
    box=cell(w)
    assert box.compare(score(box.lower),score(box.upper))
    return 'certified'


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    requests=[' '.join([law,op,*[float(d).hex() for d in (a,b,*x)]]) for law,op,a,b,x in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(requests)+'\n',text=True).splitlines()
    stats=Counter()
    for row,line in zip(rows,lines,strict=True):
        status,flag,*raw=line.split()
        words=list(map(float.fromhex,raw))
        assert bool(words)==(status=='certified')
        assert int(flag)==(bool(words) and min(words)>0)
        try:
            assert check(row,status,words)==status
        except Exception:
            print(row,line)
            raise
        stats[status]+=1
    print(len(rows),stats)
