"""Compare Skellam cells with 0F1 sums, rational face tests and moment bounds."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, decode


def cases(campaign):
    if campaign:
        rng = random.Random(90505)
        for _ in range(80):
            xs = [rng.randint(-16, 16) for _ in range(rng.randint(1, 9))]
            for mode in ('first', 'second'):
                yield mode, 2.**rng.uniform(-12, 12), xs
            k = rng.randint(1, 40)
            yield 'joint', 0., [k]*rng.randint(1, 8)+[-k]*rng.randint(1, 8)
        return
    for h, xs in [
            (0., []), (-1., [0]), (math.inf, [1]), (math.nan, [2]),
            (0., [0]), (0., [-1]), (0., [1, 2, 4]), (0., [2**53+1]),
            (0., [2**53+3]), (0., [2**63-1]), (1., [0]),
            (math.nextafter(1., 2.), [0]), (math.nextafter(1., 0.), [0]),
            (2., [-1]), (3., [-1, -2]), (1., [-1, 1]),
            (.125, [0, 1, 2]), (3., [1024, 1]), (1., [1025]),
            (1., list(range(65))), (math.ulp(0.), [0, 1]),
            (sys.float_info.max, [0, 1, -2])]:
        yield 'second', h, xs
        yield 'first', h, [-x for x in xs]
    yield 'first', 0., [-2**63]
    for xs in [[], [0], [1], [-1], [2**53+3], [-2**63], [0, 1],
               [-1, 1], [1, 1, -1], [-2, 2, -2], [1024, -1024], [-1025, 1025]]:
        yield 'joint', 0., xs


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def pairs(k, q):
    # Differentiate the paired-count hypergeometric series with argument q.
    return q/(k+1)*mp.hyp0f1(k+2, q)/mp.hyp0f1(k+1, q)


def check(mode, h, xs, out):
    if not xs or not math.isfinite(h) or h<0:
        return 'invalid'
    n = len(xs)
    if mode=='joint':
        k = abs(xs[0])
        if any(abs(x)!=k for x in xs):
            return 'deferred'
        if min(xs)==max(xs):
            assert out==[bits(float(max(xs[0],0))), bits(float(max(-xs[0],0)))]
            return 'certified'
        if k>1024:
            return 'deferred'
        for orient, w in zip((1,-1), out, strict=True):
            d = Q(orient*sum(xs),n)
            def score(c):
                if c<=max(d,0):
                    return 1
                return pairs(k,real(c*(c-d)))+real((k+d)/2-c)
            b = cell(decode(w))
            assert b.compare(score(b.lower),score(b.upper))
        return 'certified'

    if mode=='first':
        xs = [-x for x in xs]
    if h==0:
        if min(xs)<0:
            return 'invalid'
        assert out==[bits(float(Q(sum(xs), n)))]
        return 'certified'
    counts = Counter(map(abs, xs))
    if max(counts)>1024 or len(counts)>64:
        return 'deferred'
    w, = out
    if max(xs)<=0 and Q(h)*sum(Q(1,1-x) for x in xs)<=n:
        assert w==bits(0.)
        return 'certified'
    b = cell(decode(w))
    pos = sum(max(x,0) for x in xs)
    if h==sys.float_info.max:
        # Variance lies between zero and the mean. Compare the induced
        # quadratic bounds with c-pos/n using only rational arithmetic.
        for c, offset in [(b.lower, max(counts)+1), (b.upper, 0)]:
            target = c-Q(pos,n)
            assert target>0
            diff = c*Q(h)-target*(target+offset)
            assert diff>0 if offset else diff<0
        return 'certified'

    def score(c):
        q = real(c*Q(h))
        return real(pos-n*c)+mp.fsum(nk*pairs(k,q) for k,nk in counts.items())
    assert b.compare(score(b.lower), score(b.upper))
    return 'certified'


if __name__=='__main__':
    ap = argparse.ArgumentParser()
    ap.add_argument('exe', type=Path)
    ap.add_argument('--campaign', action='store_true')
    args = ap.parse_args()
    rows = list(cases(args.campaign))
    data = ''.join(' '.join([mode,bits(h),*map(str,xs)])+'\n' for mode,h,xs in rows)
    lines = subprocess.check_output([args.exe.resolve()], text=True, input=data).splitlines()
    mp.prec = 320
    for row, line in zip(rows, lines, strict=True):
        status, *words = line.split()
        assert bool(words)==(status=='certified')
        try:
            assert status==check(*row,words)
        except Exception:
            print(row, line)
            raise
    print(len(lines), Counter(line.split()[0] for line in lines))
