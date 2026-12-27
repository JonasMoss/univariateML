"""Tukey lambda. Verify each cut by rational partial fractions."""
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, OVERFLOW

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
    # Distinct optimal endpoints that both round to 1.
    for k in (1,2,None):
        yield None,T,k,[1]
    # A negative half-subnormal midpoint and a nonsorted reflection pairing.
    yield None,1,.5,[-T,0]
    yield None,None,.5,[4,0,1,3,4,0]
    yield None,None,.5,[1,2]*17
    yield None,1,.5,[0,1,3]
    yield None,1,.5,[-2,2]
    yield 5,None,.5,[-1,-2,3]
    # One-sided ties in both nearest-even directions and a displaced centre.
    for y in [1., math.nextafter(1.,2.)]:
        yield -2.**-53,None,None,[y,y]
    yield 3,None,None,[1,5,1]
    yield 0,None,None,[T,-T,T]
    # Shuffled replications, signed midpoint zero and a wide asymmetric pair.
    yield None,None,None,[9,9,-1,9,-1,-1]
    yield None,None,None,[-T,0]
    yield None,None,None,[-H,T]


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


def half_bracket(x, m, s, word):
    """Find two feasible points in the proposed rounding cell."""
    box = cell(word)
    lo, hi = box.lower, box.upper
    if s is None:
        lo = max(lo, max(abs(y-m) for y in x)/2)
    else:
        lo, hi = max(lo, max(x)-2*s), min(hi, min(x)+2*s)

    def sign(z):
        a, b = (m, z) if s is None else (z, s)
        if b <= 0 or max(abs(y-a) for y in x) >= 2*b:
            return None
        ts = [(y-a)/(2*b) for y in x]
        gs = [2*t/(1-t*t)-t/(2-t*t) for t in ts]
        return sum(gs) if s is not None else sum(t*g-1 for t,g in zip(ts,gs))

    left = lo if box.owns_lower and sign(lo) is not None else None
    right = hi if box.owns_upper and sign(hi) is not None else None
    while left is None or right is None:
        z = (lo+hi)/2
        assert lo < z < hi
        score = sign(z)
        assert score is not None
        if score >= 0:
            left = lo = z
        if score <= 0:
            right = hi = z
    return (left,right) if s is not None else (1/right,1/left)


def guards(row, status, words):
    mu, sigma, k, xs = row
    if status == 'unbounded' and k is not None and sigma is None:
        a = Q(xs[0] if mu is None else mu)
        sample = "!["+", ".join(f"({Q(y)} : ℚ)" for y in xs)+"]"
        yield f"#guard decide (Collapse {sample} ({a} : ℚ) ({Q(k)} : ℚ))"
        yield f"#guard !decide (Collapse {sample} ({a+1} : ℚ) ({Q(k)} : ℚ))"
        return
    if status not in ('certified','multiple'):
        return
    x = list(map(Q,xs))
    m = Q(mu) if mu is not None else (min(x)+max(x))/2
    s = Q(sigma) if sigma is not None else None
    ws = [int(bits(float.fromhex(w)),16) for w in words]

    def rat(q):
        return f"({Q(q)} : ℚ)"

    sample = "!["+", ".join(map(rat,x))+"]"
    bounds = f"{sample} {rat(min(x))} {rat(max(x))}"
    if k == .5:
        a,b = half_bracket(x,m,s,float.fromhex(words[-1]))
        bracket = f"{rat(a)} {rat(b)}"
    if k in (.5,None) and mu is None and s is None:
        order = sorted(range(len(x)), key=x.__getitem__)
        pair = [0]*len(x)
        for i,j in zip(order,reversed(order)):
            pair[i] = j

    def predicate(out):
        if k == .5:
            if s is not None:
                return f"Location {sample} {rat(s)} {bracket} {out[0]}"
            if mu is not None:
                return f"Scale {sample} {rat(m)} {bracket} {out[0]}"
            return f"Joint {sample} !{pair} {rat(m)} {bracket} {out[0]} {out[1]}"
        if s is None:
            d = max(abs(y-m) for y in x)
            if k is None:
                if mu is None:
                    return f"Balanced {sample} !{pair} {rat(m)} {rat(d)} {out[0]} {out[1]} {out[2]}"
                return f"Radius {sample} {rat(m)} {rat(d)} {out[0]} {out[1]}"
            center = "none" if mu is not None else f"(some {out[0]})"
            return f"Smallest {sample} {rat(k)} {rat(m)} {rat(d)} {center} {out[-1]}"
        if mu is not None:
            return f"Shape {sample} {rat(m)} {rat(s)} {out[0]}"
        end = f"(some {out[1]})" if status == 'multiple' else "none"
        if k is None:
            return f"Cover {bounds} {rat(s)} {out[0]} {end} {out[-1]}"
        return f"Interval {bounds} {rat(s)} {rat(k)} {out[0]} {end}"

    yield f"#guard decide ({predicate(ws)})"
    for i,w in enumerate(ws):
        for mask in ([1,2**63] if w % 2**63 == 0 else [1]):
            bad = ws.copy()
            bad[i] ^= mask
            yield f"#guard !decide ({predicate(bad)})"
    if k is None and s is None and mu is not None:
        # Keep the maximum radius and both output words, add a nearer point.
        near = sample[:-1] + ", " + rat((x[0]+m)/2) + "]"
        yield f"#guard !decide ({predicate(ws).replace(sample,near)})"
    if k is None and mu is None and s is None:
        # Change multiplicity without changing either endpoint on replicated pairs.
        changed = sample.replace(rat(x[0]),rat(2*m-x[0]),1)
        yield f"#guard !decide ({predicate(ws).replace(sample,changed)})"
    if k in (.5,None) and mu is None and s is None:
        wrong = predicate(ws).replace(f"!{pair}", "(fun i => i)")
        yield f"#guard !decide ({wrong})"
    if status == 'multiple':
        yield f"#guard !decide ({predicate(ws).replace(f'(some {ws[1]})','none')})"


if __name__=='__main__':
    rows=list(cases('--campaign' in sys.argv))
    requests=[' '.join('*' if v is None else float(v).hex() for v in [a,b,c,*xs]) for a,b,c,xs in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(requests)+'\n',text=True).splitlines()
    checks = ["import UnivariateML.Family.TukeyCheck", "open UnivariateML.TukeyCheck"]
    counts=Counter()
    for row,line in zip(rows,lines,strict=True):
        status,d,*w=line.split()
        assert bool(w)==(status in ('certified','multiple'))
        try:
            assert check(row,list(map(float.fromhex,w)),int(d))==status
        except Exception:
            print(row,line)
            raise
        if '--lean' in sys.argv:
            checks.extend(guards(row,status,w))
        counts[status]+=1
    print(len(rows),counts)
    if '--lean' in sys.argv:
        src = "\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
