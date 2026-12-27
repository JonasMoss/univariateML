"""Independent checks of likelihood cuts and rounded support."""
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
        rng = random.Random(90277)
        for _ in range(48):
            x = [rng.randint(-30, 30)/8 for _ in range(rng.randint(2, 9))]
            k = rng.choice([-1, -.875, -.5, 0, .125, .5, 1, 1.3, 3])
            yield 'p', min(x)-1, k, x
            yield 'j', 0, k, x
            yield 'l', rng.uniform(.3, 3), k, x
            yield 'r', 0, -1, x
            yield 's', rng.uniform(-4, 4), -1, x
            yield 't', 0, 0, [min(x), max(x), max(x)]
        return
    for op in 'pjlstr':
        yield op, 1, 0, []
        yield op, 1, 0, [math.nan]
    for op in 'pj':
        for k in [-2, -1, -.5, 0, 1, 2, 3]:
            yield op, 0, k, [0, 1, 2]
        # Repeated minima straddling the exact collapse threshold.
        for k in (math.nextafter(.5, 0.), .5, math.nextafter(.5, 1.)):
            yield op, 0, k, [0, 0, 1]
        for k in (math.nextafter(-1., -2.), math.nextafter(-1., 0.), -T, T):
            yield op, 0, k, [0, T, 1]
        yield op, 0, 0, [0, T]
        yield op, 0, 0, [0, 3*T]
        yield op, 0, -.5, [0, T]
        yield op, 0, -.75, [0, 0]
        yield op, 0, H, [0, 1]
    yield 'p', 0, H, [T, 1]
    yield 'p', 0, 0, [1., math.nextafter(1., 2.)]
    for op in 'pj':
        yield op, -T, -1, [-T, 1]
        yield op, -H, -1, [-H, H]
        yield op, 0, 0, [0]*2
        yield op, 0, .5, [1]*129
    for k in (-1, 0):
        yield 'j', 0, k, [-0., 1.]
    # Halfway between consecutive normal words, both parities.
    for y in (1., math.nextafter(1., 2.)):
        yield 'p', -2.**-53, -1, [0., y]
        yield 'r', 0, -1, [y, math.nextafter(y, 2.)]
    yield 'p', 1, 1, [0]
    yield 'p', 0, math.inf, [1]
    for k in [-2, -1, -.5, 0, .25, 1, 2]:
        yield 'l', 1, k, [0, 1, 2]
    yield 'l', 0, 1, [0]
    yield 'l', 1, 0, [0]*129
    yield 'l', 1, -1, [-H]
    yield 'l', H, -1, [-H]
    yield 'l', 1, 1, [-.5]
    yield 'l', 1, 0, [0]
    yield 'l', T, -.5, [1]
    # Shuffled counts, the majority boundary, and rounded support loss.
    for xs in ([4,0,0,4], [4,0,4,4,0], [0,4,0,4,0], [0,1,0,2,0],
               [-H,H,H], [-T,0,0], [1,math.nextafter(1.,2.)]):
        yield 't', 0, 0, xs
    for op in 'rst':
        for x in ([0], [0,T], [-T,0], [-H,H], [0,1,1], [0,0,1], [0,1,2]):
            yield op, 0, -1, x


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def check(op, a, k, xs, words, domain):
    if not xs or not all(map(math.isfinite, [a, k, *xs])):
        return 'invalid'
    x = list(map(Q, xs))
    a, k = Q(a), Q(k)
    m, M, n = min(x), max(x), len(x)

    def exact(*targets):
        if any(abs(t)>=OVERFLOW for t in targets):
            return 'overflow'
        assert len(words)==len(targets)
        assert all(cell(w).decide(t,t)=='certified' for w,t in zip(words,targets))
        return 'certified'

    if op in 'pj':
        if op=='j':
            a=m
        if m<a:
            return 'invalid'
        z=x.count(a)
        if k < -1 or M==a or z*k>n-z:
            return 'unbounded'
        if z*k==n-z:
            return 'unattained'
        if n>128 and k!=-1:
            return 'deferred'
        if k==-1 and M-a>=OVERFLOW:
            return 'overflow'
        if op=='j':
            assert bits(words.pop(0))==bits(float(a))
        w,=words
        def score(c):
            if k==-1:
                return M-a-c
            if c<=0 or c+k*(M-a)<=0:
                return 1
            return sum((y-a-c)/(c+k*(y-a)) for y in x)
        box=cell(w)
        assert box.compare(score(box.lower),score(box.upper))
        assert domain==(w>0 and (Q(w)>=M-a if k==-1 else Q(w)+k*(M-a)>0))
        return 'certified'
    if op=='l':
        if a<=0:
            return 'invalid'
        if k < -1:
            return 'unbounded'
        if n>128:
            return 'deferred'
        if k==-1:
            if words:
                assert domain==(Q(words[0])+a>=M)
            return exact(M-a)
        w,=words
        def score(c):
            if any(a+k*(v-c)<=0 for v in x):
                return -1 if k>0 else 1
            if k and abs(k.numerator)==1 and k.denominator<=8:
                t=[1+k*(v-c)/a for v in x]
                return sum((1+k-y**int(-1/k))/y for y in t)
            if not k and all(v==c for v in x):
                return 0
            def loglike(mu):
                z=[(real(v)-mu)/real(a) for v in x]
                if not k:
                    return -mp.fsum(v+mp.exp(-v) for v in z)
                t=[1+real(k)*v for v in z]
                return -mp.fsum((1+1/real(k))*mp.log(v)+v**(-1/real(k)) for v in t)
            return mp.diff(loglike, real(c))
        box=cell(w)
        assert box.compare(score(box.lower),score(box.upper))
        assert domain==all(a+k*(v-Q(w))>0 for v in x)
        return 'certified'
    if op=='s':
        s=max(M-a, a-sum(x)/n)
        if not s:
            return 'unbounded'
        if words:
            assert domain==(words[0]>0 and Q(words[0])>=M-a)
        return exact(s)
    if m==M or (op=='t' and 2*x.count(m)>n):
        return 'unbounded'
    if op=='t' and len(set(x))>2:
        return 'deferred'
    mu=sum(x)/n
    if words:
        assert domain==(words[1]>0 and Q(words[0])+Q(words[1])>=M)
    return exact(mu,M-mu,*([-1] if op=='t' else []))


def guards(row, status, words):
    op, a, k, xs = row
    if op in 'pj':
        if status not in ('certified', 'unattained', 'unbounded'):
            return
        if op == 'j':
            a = min(xs)
    elif op == 't':
        if status not in ('certified', 'unbounded'):
            return
    elif k != -1 or status != 'certified':
        return

    def rat(z):
        return f"({Q(z)} : ℚ)"

    sample = "![" + ", ".join(map(rat, xs)) + "]"
    if len(set(xs)) == 1:
        sample = f"(fun _ : Fin {len(xs)} => {rat(xs[0])})"
    args = f"{sample} {rat(max(xs))}"

    base = f"{sample} {rat(a)} {rat(k)}"
    if op == 't' and status == 'unbounded':
        yield f"#guard decide (Majority {sample} {rat(min(xs))})"
        yield f"#guard !decide (Majority {sample} {rat(Q(min(xs))+1)})"
        return
    if status != 'certified':
        critical = f"GPDCheck.Critical {base} {str(op == 'j').lower()}"
        diverges = f"GPDCheck.Unbounded {base}"
        good, bad = (critical, diverges) if status == 'unattained' else (diverges, critical)
        yield f"#guard decide ({good})"
        yield f"#guard !decide ({bad})"
        return

    def predicate(ws):
        if op == 't':
            return f"TwoLevel {sample} {rat(min(xs))} {rat(max(xs))} {ws[0]} {ws[1]} {ws[2]}"
        if op == 'r':
            return f"Joint {args} {ws[0]} {ws[1]}"
        if op in 'ls':
            name = 'Location' if op == 'l' else 'Scale'
            return f"{name} {args} {rat(a)} {ws[0]}"
        if k != -1:
            threshold = 'none' if op == 'p' else f'(some {ws[0]})'
            return f"GPDCheck.Accept {base} {threshold} {ws[-1]}"
        if op == 'p':
            return f"Pareto {args} {rat(a)} none {ws[0]}"
        return f"Pareto {args} {rat(min(xs))} (some {ws[0]}) {ws[1]}"

    ws = [int(bits(float.fromhex(w)), 16) for w in words]
    yield f"#guard decide ({predicate(ws)})"
    if op == 't':
        yield f"#guard !decide (Majority {sample} {rat(min(xs))})"
        if xs == [4,0,0,4]:
            # Same mean, extrema and candidate words, but two interior points.
            yield f"#guard !decide ({predicate(ws).replace(sample, '![4,0,1,3]')})"
    for i, w in enumerate(ws):
        # Change each free word independently, including the sign of rounded zero.
        for mask in ([1, 1 << 63] if w % (1 << 63) == 0 else [1]):
            bad = ws.copy()
            bad[i] ^= mask
            yield f"#guard !decide ({predicate(bad)})"


if __name__=='__main__':
    mp.prec=320
    rows=list(cases('--campaign' in sys.argv))
    requests=[' '.join([op, *[float(d).hex() for d in (a,k,*x)]]) for op,a,k,x in rows]
    lines=subprocess.check_output([sys.argv[1]],input='\n'.join(requests)+'\n',text=True).splitlines()
    stats=Counter()
    checks = ["import UnivariateML.Family.GPDCheck", "open UnivariateML",
              "open UnivariateML.ExtremeValueCheck"]
    for row,line in zip(rows,lines,strict=True):
        status, flag, *words=line.split()
        assert bool(words)==(status=='certified') and (words or flag=='0')
        try:
            assert check(*row, list(map(float.fromhex,words)),bool(int(flag)))==status
        except Exception:
            print(row,line)
            raise
        stats[status]+=1
        if '--lean' in sys.argv:
            checks.extend(guards(row, status, words))
    print(len(rows),stats)

    if '--lean' in sys.argv:
        src = "\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
