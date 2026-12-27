"""Replay public GED scales using shifted log gamma differences."""
from fractions import Fraction as F
import subprocess

from mpmath import mp

from arb_replay import power_ball, rat, replay
from gamma_ratio import ratio
from ged_knots import evidence
from gengamma_profile import logarithms
from power_cut import proposals, vector
from verifier import cell, decode


def location_box(xs, p, word):
    """Refine the cell, preserving exact rational probes for Lean."""
    c = cell(decode(word))
    a,b = c.lower,c.upper
    with mp.workprec(192):
        exponent = mp.mpf(p.numerator)/p.denominator - 1
        for _ in range(32):
            mid = (a+b)/2
            diffs = [x-mid for x in xs]
            score = mp.fsum(mp.sign(d.numerator)*(mp.mpf(abs(d.numerator))/d.denominator)**exponent
                            for d in diffs)
            if score>0:
                a = mid
            else:
                b = mid
    return max(c.lower,2*a-b),min(c.upper,2*b-a)


def loss_bounds(exe, checks, tag, xs, p, u, a, b):
    pairs = [(max(0,x-b,a-x)/u, max(x-a,b-x)/u) for x in xs]
    distances = sorted({z for pair in pairs for z in pair if z})
    query = "".join(f"power {z} {p}\n" for z in distances)
    raw = subprocess.check_output([exe], input=query, text=True).splitlines()
    names = {0:"none"}
    bounds = {0:(F(0),F(0))}
    for j,(z,line) in enumerate(zip(distances, raw, strict=True)):
        _,ball = power_ball(line)
        name = f"loss{tag}_{j}"
        checks.append(f"def {name} : UnivariateML.Generic.ArbReplay.PowerBall := {ball}")
        names[z] = f"some {name}"
        # PowerBall.value uses the outer endpoints of the final two exponentials.
        fields = list(map(int,line.split()))
        bounds[z] = fields[-11]*F(2)**fields[-9],fields[-2]*F(2)**fields[-1]
    e = vector(f"({names[l]},{names[h]})" for l,h in pairs)
    lo = p*sum(bounds[l][0] for l,h in pairs)/len(xs)
    hi = p*sum(bounds[h][1] for l,h in pairs)/len(xs)
    return e,lo,hi


def scale_witness(exe, checks, tag, xs, p, u, a, b, sd, gamma):
    e,lo,hi = loss_bounds(exe,checks,tag,xs,p,u,a,b)
    cut = cell(decode(sd))
    _,logs = logarithms(exe,[lo,hi,cut.lower/u,cut.upper/u])
    checks.append(f"def sd{tag} : UnivariateML.GEDScaleCheck.Witness {len(xs)} := "
                  f"let l : Fin 4 → UnivariateML.Generic.ArbReplay.LogBall := {logs}; "
                  f"⟨{e},{gamma},l 0,l 1,l 2,l 3⟩")
    return f"sd{tag}"


def replay_scales(exe, rows, lines, mode):
    checks, gamma = [], {}
    for i,((op,shape,h,sample),line) in enumerate(zip(rows,lines,strict=True)):
        status,_,*words = line.split()
        if op!=mode or shape in (.5,1,2) or status not in ("certified","multiple"):
            continue
        xs,p = list(map(F,sample)),F(shape)
        if p not in gamma:
            gamma[p] = f"ratio{i}"
            g,_,_ = ratio(exe,1/p,3/p)
            checks.append(f"def ratio{i} : UnivariateML.GammaRatioCheck.Witness := {g}")
        data = vector(map(rat,xs))
        sd = words.pop()
        if op=="joint":
            assert len(words)==(2 if status=="multiple" else 1)
            if status=="multiple":
                assert p<1 and decode(words[0])<decode(words[1])
        w = int(sd,16)
        u = max(map(abs,xs)) or F(1)
        if op=="sd":
            a = b = F(h)
            u = max(u,abs(a))
        elif p<1 or decode(words[0])==0:
            a = b = F(decode(words[0]))
        else:
            a,b = location_box(xs,p,words[0])
        cert = scale_witness(exe,checks,i,xs,p,u,a,b,sd,gamma[p])
        args = f"{data} {rat(p)} {rat(u)}"
        if op=="sd":
            call = f"Held {args} {rat(a)} {w} {cert}"
        else:
            call = joint_call(exe,checks,i,xs,p,u,a,b,words,w,cert,args)
        checks.append(f"#guard decide ({call})")
        checks.append(f"#guard !decide (UnivariateML.GEDScaleCheck.Valid {args} "
                      f"⟨{rat(a)},{rat(b)}⟩ {w^1} {cert})")
    module = "GEDScaleCheck" if mode=="sd" else "GEDJointCheck"
    replay(f"UnivariateML.Family.{module}",f"UnivariateML.{module}",checks)


def joint_call(exe,checks,i,xs,p,u,a,b,words,w,cert,args):
    m = int(words[0],16)
    if p<1 or m==0:
        order = sorted(range(len(xs)),key=xs.__getitem__)
        perm = dict(zip(order,reversed(order)))
        r = vector(str(perm[j]) for j in range(len(xs)))
        if p<1:
            last = F(decode(words[-1]))
            e = evidence(exe,checks,i,xs,p,u)
            bad = a if a<last else max(xs)+1
            checks.append(f"#guard !decide (Knots {args} {rat(a)} {rat(bad)} {r} {e} {w} {cert})")
            return f"Knots {args} {rat(a)} {rat(last)} {r} {e} {w} {cert}"
        loc = f"(.center {r})"
    else:
        queries = [("power",abs(x-z)/u,p-1) for z in (a,b) for x in xs]
        powers = proposals(exe, queries)
        low,high = vector(powers[:len(xs)]),vector(powers[len(xs):])
        loc = f"(.bracket ⟨{rat(a)},{rat(b)}⟩ {low} {high})"
    checks.append(f"def loc{i} : Location {len(xs)} := {loc}")
    checks.append(f"#guard !decide (Joint {args} {m^1} loc{i} {w} {cert})")
    return f"Joint {args} {m} loc{i} {w} {cert}"
