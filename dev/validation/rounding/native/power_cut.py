"""Build strict signed-cut checks from native location words and exact inputs."""
from fractions import Fraction as Q
import math
import subprocess

from arb_replay import exponential_balls, power_ball, rat, replay
from verifier import bits, cell, decode


def vector(values):
    return "![" + ",".join(values) + "]"


def proposals(exe, args):
    query = "".join(" ".join(map(str, row))+"\n" for row in args)
    lines = subprocess.check_output([exe], input=query, text=True).splitlines()
    return [power_ball(line)[1] if row[0]=="power" else exponential_balls(line,1)[0].lean()
            for row,line in zip(args,lines,strict=True)]


def ged(exe, rows, lines):
    checks = []
    for (mode,p,s,xs),line in zip(rows,lines,strict=True):
        if mode!="mean" or not p>1 or p==2 or not line.startswith("certified"):
            continue
        word = line.split()[2]
        m = decode(word)
        if m==0:
            continue
        w = int(word,16)
        c = cell(m)
        unit = Q(max(map(abs,xs)))
        queries = [("power",abs(Q(x)-q)/unit,Q(p)-1)
                   for q in (c.lower,c.upper) for x in xs]
        vals = proposals(exe,queries)
        lo,hi = vector(vals[:len(xs)]),vector(vals[len(xs):])
        call = f"Accept {vector(map(rat,xs))} {rat(p)} {rat(s)}"
        checks.append(f"#guard decide ({call} {w} {rat(unit)} {lo} {hi})")
        checks.append(f"#guard !decide ({call} {w^1} {rat(unit)} {lo} {hi})")
        checks.append(f"#guard !decide ({call} {w} {rat(unit)} {hi} {lo})")
    replay("UnivariateML.Family.GEDLocationCheck","UnivariateML.GEDLocationCheck",checks)


def gengamma(exe, rows, lines):
    checks = []
    for (mode,q,s,xs),line in zip(rows,lines,strict=True):
        if mode!="sigma" or q==0 or not line.startswith("certified"):
            continue
        m = float.fromhex(line.split()[2])
        t = Q(q)/Q(s)
        # Tiny t needs more precision near the lognormal limit.
        if m==0 or abs(t)<Q(1,2**60) or any(abs(float(t)*math.log(x))>1000 for x in xs):
            continue
        w = int(bits(m),16)
        c = cell(m)
        cuts = (c.lower,c.upper) if m>0 else (c.upper,c.lower)
        queries = [("power",Q(x),t) for x in xs]+[("exp",t*z) for z in cuts]
        *vals,lo,hi = proposals(exe,queries)
        call = f"Accept {vector(map(rat,xs))} {rat(q)} {rat(s)} {vector(vals)}"
        checks.append(f"#guard decide ({call} {lo} {hi} {w})")
        checks.append(f"#guard !decide ({call} {lo} {hi} {w^1})")
        checks.append(f"#guard !decide ({call} {hi} {lo} {w})")
    replay("UnivariateML.Family.GenGammaLocationCheck","UnivariateML.GenGammaLocationCheck",checks)


def exact_zero(rows, lines):
    checks = []
    for (mode,p,s,xs),line in zip(rows,lines,strict=True):
        if not line.startswith("certified"):
            continue
        value = line.split()[2]
        if mode=="mean" and p>1 and p!=2 and decode(value)==0:
            order = sorted(range(len(xs)),key=xs.__getitem__)
            perm = dict(zip(order,reversed(order)))
            suffix = vector(str(perm[i]) for i in range(len(xs)))
            call = "Symmetric"
            word = int(value,16)
        elif mode=="sigma" and p!=0 and float.fromhex(value)==0:
            suffix = ""
            call = "UnitMean"
            word = int(bits(float.fromhex(value)),16)
        else:
            continue
        prefix = f"{call} {vector(map(rat,xs))} {rat(p)} {rat(s)}"
        checks.append(f"#guard decide ({prefix} {word} {suffix})")
        checks.append(f"#guard !decide ({prefix} {word^1} {suffix})")
    if checks:
        replay("UnivariateML.Family.PowerLocationZero","UnivariateML.PowerLocationZero",checks)
