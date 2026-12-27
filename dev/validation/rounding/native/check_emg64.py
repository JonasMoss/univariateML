"""Compare EMG cuts with high-precision log-density derivatives."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys
from mpmath import mp

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from verifier import cell,OVERFLOW

T,H=math.ulp(0.),sys.float_info.max


def cases(campaign):
    if campaign:
        rng=random.Random(90219)
        for _ in range(72):
            xs=[rng.uniform(-4,4) for _ in range(rng.randint(2,8))]
            sd,rate=[2**rng.uniform(-2,2) for _ in range(2)]
            yield 'm',sd,rate,xs
            yield 's',max(xs)+rng.choice([0.,.5]),rate,xs
            yield 'l',sum(xs)/len(xs)-sd*rng.uniform(.75,3.),sd,xs
        return
    for op in 'msl':
        for xs in [[],[math.inf],[1]*129,[1],[2],[-1],[0,1],[-2,0,1],[0,1,2]]:
            yield op,1,1,xs
        for a,b in [(math.nan,1),(1,0),(1,-1),(1,math.inf)]:
            yield op,a,b,[1]
    yield 'm',0,1,[1]
    yield 'm',T,H,[T]
    yield 'm',H,T,[0]
    yield 'm',1,H,[0]
    yield 's',0,1,[-T]
    yield 's',0,T,[-H]
    yield 's',0,H,[-T]
    yield 'l',0,T,[T]
    yield 'l',0,1,[H]
    yield 'l',0,1,[-2,1]
    yield 'l',0,1,[-1,1]
    yield 'l',0,1,[-2,3]
    yield 'l',0,1,[.5]
    yield 'l',0,1,[0,1]
    yield 'l',0,1,[0,.125,.75]


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def check(row,words,domain):
    op,a,b,xs=row
    if not xs or not all(map(math.isfinite,[a,b,*xs])) or b<=0 or (op=='m' and a<=0):
        return 'invalid'
    if len(xs)>128:
        return 'deferred'
    if op=='s':
        if max(xs)>a:
            return 'deferred'
        if min(xs)==a:
            return 'unattained'
    if op=='l' and sum(map(Q,xs))<=len(xs)*Q(a):
        return 'unattained' if max(xs)<=a or Q(max(xs))-Q(min(xs))<=2*Q(b) else 'deferred'
    extreme=any(v and abs(math.frexp(v)[1])>100 for v in [a,b,*xs])
    with mp.workprec(5000 if extreme else 320):
        x=list(map(mp.mpf,xs))
        a,b=mp.mpf(a),mp.mpf(b)

        def score(cut):
            if op!='m' and cut<=0:
                return 1
            t=real(cut)
            def params(f):
                return (f,a,b) if op=='m' else (a,f,b) if op=='s' else (a,b,f)
            if extreme:
                # Direct analytic derivatives in original coordinates.
                m,s,l=params(t)
                def term(y):
                    z=(y-m)/s-l*s
                    if z<-1e100:
                        R=-z
                        for j in range(12,0,-1):
                            R=-z+j/R
                    elif z>1e100:
                        R=mp.mpf(0)
                    else:
                        R=mp.npdf(z)/mp.ncdf(z)
                    if op=='m':
                        return l-R/s
                    if op=='s':
                        return l*l*s-((y-m)/s**2+l)*R
                    return 1/l+m-y+l*s*s-s*R
                return mp.fsum(term(y) for y in x)

            def loglike(f):
                m,s,l=params(f)
                return mp.fsum(mp.log(l)+l*(m-y)+(l*s)**2/2+
                               mp.log(mp.ncdf((y-m)/s-l*s)) for y in x)
            return mp.diff(loglike,t)
        if not words:
            assert score(OVERFLOW)>0 or (op=='m' and score(-OVERFLOW)<0)
            return 'overflow'
        w,=words
        box=cell(w)
        assert box.compare(score(box.lower),score(box.upper))
        assert domain==(op=='m' or w>0)
        return 'certified'


if __name__=='__main__':
    rows=list(cases('--campaign' in sys.argv))
    lines=[' '.join([op,*[float(v).hex() for v in (a,b,*x)]]) for op,a,b,x in rows]
    out=subprocess.check_output([sys.argv[1]],input='\n'.join(lines)+'\n',text=True).splitlines()
    stats=Counter()
    for row,line in zip(rows,out,strict=True):
        status,domain,*words=line.split()
        assert bool(words)==(status=='certified') and (words or domain=='0')
        try:
            assert status==check(row,list(map(float.fromhex,words)),int(domain))
        except Exception:
            print(row,line)
            raise
        stats[status]+=1
    print(len(rows),stats)
