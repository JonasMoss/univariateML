"""Check fixed-shape GED fits against high precision minimizers and SDs."""
import argparse
from collections import Counter
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, decode, OVERFLOW


def cases(campaign):
    if campaign:
        rng = random.Random(7390)
        for mode in ("mean", "joint", "sd"):
            for p in (.5, .9, 1., 1.25, 2., 3.75, 10.):
                for _ in range(8):
                    u = 2.**rng.randint(-990, 990)
                    xs = [rng.uniform(-5, 5)*u for _ in range(rng.randint(2, 8))]
                    yield mode, p, u, xs
        return
    tiny, top = math.ulp(0.), sys.float_info.max
    for mode in ("mean", "joint", "sd"):
        for p, xs in [(.5, [0., 2.]), (.7, [1., 1., 2., 4.]),
                      (1., [1., 2., 3., 4.]), (1., [1., 1., 2.]),
                      (1.25, [1., 2., 7.]), (3., [-1., 0., 1.]), (2., [1., 1.]),
                      (2., [1., math.nextafter(1., 2.)]), (2., [-tiny, 0.]),
                      (2., [-top, top]), (1., [-top, top]),
                      (2., []), (-1., [2.]), (math.nan, [0.]), (1., [math.inf]),
                      (2., [1., math.nan]), (2., [1., 2.]*257)]:
            yield mode, p, 1., xs
    yield "mean", 2., 0., [1.]
    yield "sd", .5, math.nan, [1.]
    yield "sd", 2., 0., [0., 0., 0., tiny]
    yield "sd", 2., 0., [0., 0., 0., 3*tiny]
    yield "sd", 2., -top, [top]


def scale_stress():
    # Exercise the general ratio path even one binary64 step from Gaussian.
    for p, exponent, sample in [
        (.625, -1000, [-3., 3.]),
        (.8, 980, [1., 1., 2., 4.]),
        (math.nextafter(2., 1.), 0, [-5., 0., 2., 4.]),
        (math.nextafter(2., 3.), 0, [-5., 0., 2., 4.]),
        (math.pi, -970, [-2., 1., 5.]),
        (17.25, 990, [-4., 0., 4.]),
    ]:
        u = 2.**exponent
        for mode in ("sd", "joint"):
            yield mode, p, u, [x*u for x in sample]


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def inside(word, target):
    c = cell(decode(word))
    assert c.compare(target-real(c.lower), target-real(c.upper)), (word, target)


def check(row, line):
    mode, p, h, xs = row
    status, domain, *words = line.split()
    if not xs or not all(map(math.isfinite, [h,p,*xs])) or p<=0 or (mode=="mean" and h<=0):
        assert line=="invalid 0"
        return
    if mode!="mean" and min(xs)==max(xs) and (mode=="joint" or xs[0]==h):
        assert line=="unbounded 0"
        return
    if len(xs)>512:
        assert line=="deferred 0"
        return
    p = mp.mpf(p)
    xs = sorted(map(mp.mpf, xs))
    def total(m):
        return mp.fsum(abs(x-m)**p for x in xs)
    if mode=="sd":
        loc = [mp.mpf(h)]
    elif p<1:
        vals = {x: total(x) for x in set(xs)}
        loc = sorted(x for x,v in vals.items() if v==min(vals.values()))
    elif p==1:
        loc = sorted({xs[(len(xs)-1)//2], xs[len(xs)//2]})
    elif p==2:
        loc = [mp.fsum(xs)/len(xs)]
    else:
        l, r = xs[0], xs[-1]
        for _ in range(140):
            m = (l+r)/2
            score = mp.fsum(mp.sign(x-m)*abs(x-m)**(p-1) for x in xs)
            if score==0:
                break
            if score>0:
                l=m
            else:
                r=m
        loc = [m]
    if mode!="mean":
        v = total(loc[0])/len(xs)
        sd = mp.sqrt(v) if p==2 else mp.exp((mp.log(p*v))/p +
             (mp.loggamma(3/p)-mp.loggamma(1/p))/2)
        if sd>=real(OVERFLOW):
            assert line=="overflow 0"
            return
        sw = words.pop()
        inside(sw, sd)
    assert int(domain)==(mode=="mean" or decode(sw)>0)
    assert status==("certified" if len(loc)==1 else "interval" if p==1 else "multiple")
    for w, y in zip(words, [] if mode=="sd" else loc, strict=True):
        inside(w, y)


if __name__=="__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    suite = parser.add_mutually_exclusive_group()
    suite.add_argument("--campaign", action="store_true")
    suite.add_argument("--scale-stress", action="store_true")
    parser.add_argument("--lean", type=Path, metavar="POWER_EXE")
    args = parser.parse_args()
    mp.prec = 256
    samples = list(scale_stress() if args.scale_stress else cases(args.campaign))
    lines = [" ".join([mode,bits(p),bits(h),*map(bits,xs)]) for mode,p,h,xs in samples]
    out = subprocess.check_output([args.exe.resolve()], text=True, input="\n".join(lines)+"\n")
    for row, result in zip(samples,out.splitlines(),strict=True):
        try:
            check(row,result)
        except (AssertionError, IndexError, ValueError) as e:
            raise AssertionError((row,result)) from e
    print(len(samples), Counter(line.split()[0] for line in out.splitlines()))
    if args.lean:
        from ged_knots import replay_knots
        from ged_scale import replay_scales
        from ged_median import replay_median
        from ged_normal import replay_normal
        from power_cut import exact_zero, ged

        results = out.splitlines()
        if not args.scale_stress:
            exact_zero(samples, results)
            replay_median(samples, results)
            ged(args.lean.resolve(), samples, results)
            replay_normal(samples, results)
            replay_knots(args.lean.resolve(), samples, results)
        for mode in ("sd", "joint"):
            replay_scales(args.lean.resolve(), samples, results, mode)
