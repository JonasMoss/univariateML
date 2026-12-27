"""Check the public slant and scale words of the Azzalini skew-t pilot."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys
from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, OVERFLOW

T, H = math.ulp(0.), sys.float_info.max


def cases(campaign):
    if campaign:
        rng=random.Random(902024)
        for _ in range(64):
            m=rng.randint(-5,5)
            w=rng.uniform(.5,2)
            nu=rng.choice([.5,1.,1.75,3.,5.,7.5,12.])
            x=[m-rng.uniform(.5,3),m+rng.uniform(.5,3)]
            x.extend(m+rng.uniform(-3,3) for _ in range(rng.randint(0,4)))
            yield 'a',m,w,nu,x
            yield 's',m,w,nu,x
            d=[rng.randrange(1,64)/8 for _ in range(4)]
            yield 'j',m,w,nu,[m+r for r in d]+[m-r for r in d]
        return
    for op in 'asj':
        for x in [[],[0],[1],[-1,1],[-1,0,0,1],[-1,2],[1,-1,math.nan],
                  [-T,T],[-H,H],[-1,1]*65]:
            yield op,0,1,1,x
        yield op,math.inf,1,1,[1,2]
        yield op,0,1,0,[1,2]
        yield op,0,1,math.nan,[1,2]
    for x in [[0,0,1],[-1,0,0],[0,0,0],[-1,1,1],[-1,-1,1],[-1,0,1,2],[-2,1,1],[1,-1]*17+[1]]:
        yield 'a',0,.75,4,x
    yield 'a',0,0,1,[-1,2]
    yield 'a',0,math.inf,1,[-1,2]
    yield 'a',0,1,129,[-1,2]
    yield 'a',0,1,129,[-1,1]
    yield 'a',0,1,2,[-1,math.nextafter(1,2)]
    yield 'a',0,T,1,[-T,2*T]
    yield 'a',0,H,1,[-H,H/2]
    yield 's',-H,1,2,[H]
    for mode in 'sj':
        yield mode,0,1,.5,[-1,0,0,1]
        yield mode,0,1,1,[-T,0,T]
        yield mode,1,1,1,[0,1,1,1,2]
        yield mode,0,1,3,[-1,0,0,1]
        # Two ties and df=2 make the optimum exactly half the outer distance.
        for d in (T,3*T):
            yield mode,0,1,2,[d,0,-d,0]


def check(row,words):
    op,m,w,nu,x=row
    if not (x and all(map(math.isfinite,[m,nu,*x])) and nu>0):
        return 'invalid'
    d=[Q(v)-Q(m) for v in x]
    paired=sorted(d)==sorted(-v for v in d)
    if op=='a':
        if not (math.isfinite(w) and w>0):
            return 'invalid'
        if not any(d):
            return 'multiple'
        if min(d)>=0 or max(d)<=0:
            return 'unattained'
    if len(d)>128:
        return 'deferred'
    if op=='a':
        if paired:
            assert words==[0.] and math.copysign(1,words[0])>0
            return 'certified'
        if len(d)>32 or nu>128:
            return 'deferred'
        def real(t):
            return mp.mpf(t.numerator)/t.denominator
        z=[real(v)/w for v in d]
        df=mp.mpf(nu)+1
        def loglike(alpha):
            def factor(y):
                t=alpha*y/mp.sqrt(nu+y*y)
                return mp.log1p(mp.sign(t)*mp.betainc(.5,df/2,0,t*t/(1+t*t),regularized=True))
            return mp.fsum(factor(y) for y in z)
        a,=words
        c=cell(a)
        assert c.compare(mp.diff(loglike,real(c.lower)),mp.diff(loglike,real(c.upper)))
        return 'certified'
    if op=='j' and not paired:
        return 'deferred'
    count=d.count(0)
    limit=Q(nu)*(len(d)-count)-count
    if limit<=0:
        return 'unbounded' if limit<0 else 'unattained'
    def score(c):
        if c<=0:
            return limit
        return sum((1+Q(nu))*v*v/(v*v+Q(nu)*c*c) for v in d)-len(d)
    if score(OVERFLOW)>=0:
        return 'overflow'
    assert words[1:]==([0.] if op=='j' else [])
    c=cell(words[0])
    assert c.compare(score(c.lower),score(c.upper))
    return 'certified'


def guards(row, status, words):
    op,m,w,nu,x = row
    if status in ('invalid','deferred'):
        return
    def rat(z):
        return f"({Q(z)} : ℚ)"
    sample = "![" + ",".join(map(rat,x)) + "]"
    base = f"{sample} {rat(m)} {rat(nu)}"
    order = sorted(range(len(x)),key=x.__getitem__)
    pair = [0]*len(x)
    for i,j in zip(order,reversed(order)):
        pair[i] = j
    if op == 'a':
        if status == 'multiple':
            yield f"#guard decide (Flat {base} {rat(w)})"
            yield f"#guard !decide (Flat {base} 0)"
            return
        if status == 'unattained':
            right = min(x) >= m
            yield f"#guard decide (OneSide {base} {rat(w)} {str(right).lower()})"
            yield f"#guard !decide (OneSide {base} {rat(w)} {str(not right).lower()})"
            return
        if not all(Q(x[i])+Q(x[j])==2*Q(m) for i,j in enumerate(pair)):
            return
    if status == 'unbounded':
        yield f"#guard decide (Collapse {base})"
        yield f"#guard !decide (Critical {base})"
        return
    if status == 'unattained':
        pred = f"JointCritical {base} !{pair}" if op=='j' else f"Critical {base}"
        yield f"#guard decide ({pred})"
        yield f"#guard !decide (Collapse {base})"
        return

    def predicate(ws):
        if op == 'a':
            return f"Slant {base} {rat(w)} !{pair} {ws[0]}"
        out = f"(some {ws[0]})" if ws else "none"
        if op == 's':
            return f"Scale {base} {out}"
        return f"Joint {base} !{pair} {out} {ws[1] if ws else 0}"

    ws = [int(bits(y),16) for y in words]
    yield f"#guard decide ({predicate(ws)})"
    if not ws:
        yield f"#guard !decide ({predicate([0x7fefffffffffffff,0])})"
    for i,word in enumerate(ws):
        for mask in ([1,1<<63] if word == 0 else [1]):
            bad = ws.copy()
            bad[i] ^= mask
            yield f"#guard !decide ({predicate(bad)})"
    if op in 'aj':
        wrong = predicate(ws).replace(f"!{pair}", "(fun i => i)")
        yield f"#guard !decide ({wrong})"


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    data=[' '.join([op,*[float(v).hex() for v in (m,w,n,*x)]]) for op,m,w,n,x in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(data)+'\n',text=True).splitlines()
    stats=Counter()
    checks=["import UnivariateML.Family.StudentSkewCheck", "open UnivariateML.StudentSkew.Check"]
    for row,line in zip(rows,lines,strict=True):
        status,flag,*raw=line.split()
        words=list(map(float.fromhex,raw))
        assert bool(words)==(status=='certified')
        assert int(flag)==(bool(words) and (row[0]=='a' or words[0]>0))
        try:
            assert check(row,words)==status
        except Exception:
            print(row,line)
            raise
        stats[status]+=1
        if '--lean' in sys.argv:
            checks.extend(guards(row,status,words))
    print(len(rows),stats)
    if '--lean' in sys.argv:
        src="\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"],input=src,text=True,check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:",src.count("#guard decide"),"accepted,",src.count("#guard !"),"rejected")
