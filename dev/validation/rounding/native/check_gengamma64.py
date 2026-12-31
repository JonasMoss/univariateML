"""Check native fixed-Q fits with independent high-precision controls."""
import argparse
from collections import Counter
from pathlib import Path
import math
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import OVERFLOW, cell

T, H = math.ulp(0.), sys.float_info.max


def cases(campaign):
    if campaign:
        rng = random.Random(90432)
        for _ in range(50):
            x = [math.exp(rng.uniform(-8, 8)) for _ in range(rng.randrange(2, 7))]
            q = rng.choice([-3, -1, -.125, 0., .125, .7, 1., 3.])
            yield "joint", q, 0, x
            yield "mu", q, rng.uniform(-2, 2), x
            yield "sigma", q, math.exp(rng.uniform(-2, 2)), x
        return
    for op in ["joint", "mu", "sigma"]:
        for x in [[], [0], [-1], [math.nan], [math.inf], [1]*129]:
            yield op, 1, 1, x
        yield op, math.inf, 1, [2]
        for q in [-2, 0, .5, 1, T]:
            for x in [[1, 1], [1, 2, 2], [1., math.nextafter(1., 2.)]]:
                yield op, q, 1, x
        yield op, -1, 1, [T, H]
        yield op, 0, 1, [.25, 4.]
    yield "mu", -3, 0, [1]
    yield "mu", 3, math.nan, [1]
    yield "mu", 0, T, [1]
    yield "mu", 0, H, [1]
    yield "mu", H, -H, [1]
    yield "sigma", 1, 0, [1]
    yield "sigma", 1, -1, [1]
    yield "sigma", 1, 1, [.5, 1.5]
    yield "sigma", 0, H, [T, H]
    yield "joint", H, 0, [1., math.nextafter(1., 2.)]


def control(op, q, h, x):
    if (not x or any(v<=0 or not math.isfinite(v) for v in x)
            or not math.isfinite(q) or not math.isfinite(h) or (op=="sigma" and h<=0)):
        return "invalid"
    if len(set(x))==1 and (op=="joint" or (op=="mu" and x[0]==1 and h==0)):
        return "unbounded"
    if len(x)>128:
        return "deferred"
    q, h = mp.mpf(q), mp.mpf(h)
    logs = list(map(mp.log,x))
    n = len(logs)

    def loc(s):
        if op=="mu":
            return h
        if len(set(x))==1:
            return logs[0]
        if q==0:
            return mp.log(mp.fprod(x))/n
        if q==s:
            return mp.log(mp.fsum(x)/n)
        return s/q*mp.log(mp.fsum(mp.exp(q*v/s) for v in logs)/n)

    if op=="sigma":
        return [loc(h)]
    if q==0:
        m = loc(1)
        s = mp.sqrt(mp.fsum((v-m)**2 for v in logs)/n)
    else:
        def slope(s):
            m = loc(s)
            z = [q*(v-m)/s for v in logs]
            return mp.fsum(v*mp.expm1(v) for v in z)-n*q*q
        # Solve the original scale score with the conditional location
        # substituted. Work on the logarithmic scale for extreme shapes.
        lo, hi = mp.mpf(-1200), mp.mpf(2200)
        for _ in range(128):
            mid = (lo+hi)/2
            if slope(mp.power(2,mid))>0:
                lo = mid
            else:
                hi = mid
        s = mp.power(2,(lo+hi)/2)
    if s>=int(OVERFLOW):
        return "overflow"
    return [s] if op=="mu" else [loc(s), s]


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", type=Path, metavar="POWER_EXE")
    args = parser.parse_args()
    rows = list(cases(args.campaign))
    data = "".join(" ".join([op,*[float(v).hex() for v in [q,h,*xs]]])+"\n"
                   for op,q,h,xs in rows)
    out = subprocess.check_output([args.exe.resolve()], input=data, text=True).splitlines()
    for row,line in zip(rows,out,strict=True):
        op,q,h,xs = row
        mp.prec = 2600 if q in (T,H) else 320
        status,domain,*words = line.split()
        ref = control(*row)
        if isinstance(ref,str):
            assert (status,domain,words)==(ref,"0",[]), (row,line,ref)
            continue
        assert status=="certified" and len(ref)==len(words), (row,line,ref)
        assert int(domain)==(op=="sigma" or float.fromhex(words[-1])>0), (row,line)
        for word,target in zip(words,ref):
            b = cell(float.fromhex(word))
            assert b.compare(target-real(b.lower),target-real(b.upper)), (row,line,target)
    print(len(out),Counter(line.split()[0] for line in out))
    if args.lean:
        from gengamma_profile import replay_profile
        from gengamma_zero import replay_zero
        from power_cut import exact_zero, gengamma

        exact_zero(rows, out)
        gengamma(args.lean.resolve(), rows, out)
        replay_zero(rows, out)
        for mode in ("mu", "joint"):
            replay_profile(args.lean.resolve(), rows, out, mode)


if __name__=="__main__":
    main()
