"""Check shifted Gompertz likelihood signs at adjacent binary64 cuts."""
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
from verifier import bits, cell, decode, OVERFLOW

TINY, TOP = math.ulp(0.), sys.float_info.max


def cases(campaign):
    if campaign:
        rng = random.Random(90642)
        for _ in range(80):
            e = rng.randrange(-1000, 1001)
            xs = [math.ldexp(rng.randrange(1, 33), e) for _ in range(rng.randrange(1, 9))]
            yield "b", math.ldexp(rng.uniform(.01, .5), -e), xs
            yield "eta", 2.**rng.uniform(-20., 30.), xs
            yield "joint", 0., [0.]*len(xs)+xs
        return
    for hold in ("b", "eta", "joint"):
        for xs in ([], [-1.], [math.nan], [math.inf], [0.], [1.], [0., 1.],
                   [0., 0., TOP], [0., TINY], [1., 2., 3.], [1.]*4097):
            yield hold, 1., xs
    for hold in ("b", "eta"):
        for fixed, xs in [(-1., [1.]), (math.inf, [2.]), (math.nan, [1.]),
                          (0., [1., 2.]), (TINY, [TOP]), (TOP, [TINY]),
                          (TOP, [TOP]), (TINY, [TINY]), (TOP, [0., 1., TOP])]:
            yield hold, fixed, xs
    yield "b", math.log(2.), [1.]
    yield "b", math.nextafter(math.log(2.), 1.), [1.]
    for x in (709., 710., 1000.):
        yield "b", 1., [x]
    yield "eta", 0., [TOP]
    yield "eta", 0., [TINY]
    yield "eta", 0., [1., 1., TINY]
    yield "eta", TINY, [1.]
    yield "joint", 0., [0., 1., 1.]


def real(x):
    return mp.mpf(x.numerator)/x.denominator


def check(row, line):
    held, fixed, xs = row
    if (not xs or not all(math.isfinite(x) and x>=0 for x in [fixed]+xs)
            or (held=="b" and not fixed)):
        return "invalid"
    n = len(xs)
    if n > 4096:
        return "deferred"
    if held=="joint":
        if min(xs)==max(xs):
            return "unbounded"
        if 2*xs.count(0.) < n:
            return "deferred"
        fixed = 0.
    rate = held!="b"
    if rate and max(xs)==0:
        return "unbounded"
    data = list(map(Q, xs))
    total = sum(data)

    def sign(c):
        if c==0:
            # The real maximizer is nonnegative, and rate is strictly positive.
            return int(rate)
        b, eta = (c,Q(fixed)) if rate else (Q(fixed),c)
        if rate and not eta:
            return n-b*total
        if rate and n>=b*total:
            return 1
        if not rate and 2*data.count(0)>=n:
            return -1
        # Log derivatives with the density factors combined over a common
        # denominator. Recompute at high precision on near-cancellation.
        for bits_ in (256, 4608):
            with mp.workprec(bits_):
                terms = []
                h = real(eta)
                for x in data:
                    z = real(b*x)
                    v = mp.exp(-z)
                    u = -mp.expm1(-z)
                    d = 1+h*u
                    if rate:
                        terms.extend([1, -z, z*h*v*(2+h*u)/d])
                    else:
                        terms.extend([u/d, -v/d, -h*v*u/d])
                val = mp.fsum(terms)
                if abs(val)>1024*mp.eps*mp.fsum(map(abs, terms)):
                    return mp.sign(val)
        raise ArithmeticError((row, c))

    if sign(OVERFLOW)>=0:
        return "overflow"
    _, valid, word, *rest = line.split()
    assert rest==([bits(0.)] if held=="joint" else [])
    result = decode(word)
    assert not word.startswith("8") and int(valid)==(not rate or result>0)
    c = cell(result)
    assert c.compare(sign(c.lower), sign(c.upper)), (row,line)
    return "certified"


def replay_shapes(exe, rows, lines):
    from dataclasses import replace
    from arb_replay import exponential_balls, rat, replay
    requests = [(b,xs,line) for (h,b,xs),line in zip(rows,lines,strict=True)
                if h=="b" and line.split()[0] in ("certified","overflow")]
    query = "".join(" ".join(["exp",bits(b),*map(bits,xs)])+"\n" for b,xs,_ in requests)
    proposals = subprocess.check_output([exe], input=query, text=True).splitlines()
    checks = []
    for (b,xs,line),proposal in zip(requests,proposals,strict=True):
        balls = exponential_balls(proposal,len(xs))
        sample = "![" + ",".join(map(rat,xs)) + "]"
        word = int(line.split()[2],16) if line.startswith("certified") else None

        def predicate(values,w):
            out = "none" if w is None else f"(some {w})"
            return f"Accept {sample} {rat(b)} ![{','.join(ball.lean() for ball in values)}] {out}"

        checks.append(f"#guard decide ({predicate(balls,word)})")
        wrong = 0x7fefffffffffffff if word is None else word ^ 1
        checks.append(f"#guard !decide ({predicate(balls,wrong)})")
        forged = balls.copy()
        forged[0] = replace(forged[0],value="⟨0,0⟩")
        checks.append(f"#guard !decide ({predicate(forged,word)})")
    replay("UnivariateML.Family.ShiftedGompertzCheck","UnivariateML.ShiftedGompertzCheck",checks)


def replay_rates(exe, rows, lines):
    from arb_replay import exponential_balls, rat, replay
    checks = []
    for (held,a,xs),line in zip(rows,lines,strict=True):
        if held=="b" or line in ("invalid","deferred"):
            continue
        sample = "![" + ",".join(map(rat,xs)) + "]"
        if line=="unbounded":
            c = xs[0] if held=="joint" else 0
            checks.append(f"#guard decide (Escape {sample} {rat(c)})")
            checks.append(f"#guard !decide (Escape {sample} {rat(c+1)})")
            continue
        word = int(line.split()[2],16) if line.startswith("certified") else None
        top = 0x7fefffffffffffff
        if held=="joint":
            predicate = f"Joint {sample}"
            suffix = f" {int(line.split()[3],16) if word is not None else 0}"
        else:
            probes = "none"
            if a:
                cuts = [top] if word is None else [max(0,word-1),word]
                query = "".join(" ".join(["cut",f"{w:016x}",*map(bits,xs)])+"\n" for w in cuts)
                raw = subprocess.check_output([exe],input=query,text=True).splitlines()
                values = ["![" + ",".join(b.lean() for b in exponential_balls(row,len(xs))) + "]"
                          for row in raw]
                probes = f"(some ({values[0]},{values[-1]}))"
            predicate = f"Rate {sample} {rat(a)} {probes}"
            suffix = ""
        out = "none" if word is None else f"(some {word})"
        wrong = top if word is None else word ^ 1
        checks.append(f"#guard decide ({predicate} {out}{suffix})")
        if held=="joint" and word is not None:
            checks.append(f"#guard !decide ({predicate} {out} 1)")
        checks.append(f"#guard !decide ({predicate} (some {wrong}){suffix})")
    replay("UnivariateML.Family.ShiftedGompertzCheck","UnivariateML.ShiftedGompertzCheck",checks)


if __name__=="__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    rows = list(cases(args.campaign))
    query = "".join(" ".join([h, bits(f), *map(bits,xs)])+"\n" for h,f,xs in rows)
    lines = subprocess.check_output([args.exe.resolve()], input=query, text=True).splitlines()
    for row,line in zip(rows,lines,strict=True):
        assert line.split()[0]==check(row,line), (row,line)
    print(len(lines),Counter(line.split()[0] for line in lines))
    if args.lean:
        replay_rates(args.exe.resolve(), rows, lines)
        replay_shapes(args.exe.resolve(), rows, lines)
