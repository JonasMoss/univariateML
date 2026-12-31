"""Independent proposals for scale and joint Prentice replay at nonzero Q."""
from fractions import Fraction as F
import subprocess

from mpmath import mp

from arb_replay import exponential_balls, interval, rat, replay
from power_cut import proposals, vector
from verifier import bits, cell


def logarithms(exe, xs):
    query = "".join(f"log {F(x)}\n" for x in xs)
    lines = subprocess.check_output([exe], input=query, text=True).splitlines()
    boxes, terms = [], []
    for x,line in zip(xs,lines,strict=True):
        a,b,k,*rest = line.split()
        lo,hi,exponent = int(a),int(b),int(k)
        value = interval(lo,hi,exponent)
        boxes.append((lo*F(2)**exponent,hi*F(2)**exponent))
        l,r = exponential_balls(" ".join(rest),2)
        terms.append(f"⟨{value},{l.lean()},{r.lean()}⟩")
    return boxes,vector(terms)


def weights(exe, boxes, ratios):
    args = []
    for box in boxes:
        products = [t*y for t in ratios for y in box]
        args.extend([("exp",min(products)),("exp",max(products))])
    values = proposals(exe,args)
    return [f"({a},{b})" for a,b in zip(values[::2],values[1::2],strict=True)]


def bracket(xs, q, scale):
    # Refine inside the proposed word's cell. Lean checks both signs.
    c = cell(scale)
    a,b = c.lower,c.upper
    with mp.workprec(256):
        logs = list(map(mp.log,xs))
        mean = mp.fsum(logs)/len(xs)
        for _ in range(40):
            mid = (a+b)/2
            t = mp.mpf(float(q))*mid.denominator/mid.numerator
            score = mp.fsum((t*(y-mean)-mp.mpf(float(q))**2)*mp.exp(t*y) for y in logs)
            if score>0:
                a = mid
            else:
                b = mid
    return max(c.lower,2*a-b),min(c.upper,2*b-a)


def joint(exe, xs, q, boxes, logs, words):
    m,s = map(float.fromhex,words)
    a,b = bracket(xs,q,s)
    t = q/a,q/b
    low,high = [vector(weights(exe,boxes,[v])) for v in t]
    middle = vector(weights(exe,boxes,t))
    c = cell(m)
    l,h = weights(exe,[(v,v) for v in (c.lower,c.upper)],t)
    cert = f"⟨⟨{rat(a)},{rat(b)}⟩,{logs},{low},{high},{middle},{l},{h}⟩"
    return int(bits(m),16),int(bits(s),16),cert


def replay_profile(exe, rows, lines, mode):
    name = "GenGammaJointCheck" if mode=="joint" else "GenGammaScaleCheck"
    checks = []
    for i,((op,q,h,xs),line) in enumerate(zip(rows,lines,strict=True)):
        status,_,*words = line.split()
        if mode!=op or not q or status in ("invalid","deferred"):
            continue
        data = vector(map(rat,xs))
        if len(xs)>8 and min(xs)==max(xs):
            data = f"(fun _ : Fin {len(xs)} ↦ {rat(xs[0])})"
        if status=="unbounded":
            args = f"{data} {rat(q)}"
            if op=="mu":
                args += f" {rat(h)}"
            checks.append(f"#guard decide (Escape {args})")
            checks.append(f"#guard !decide (Escape {data} 0"+(" 0" if op=="mu" else "")+")")
            continue
        if not 2**-20 <= abs(q) <= 32:
            continue
        boxes,logs = logarithms(exe,xs)
        if op=="joint":
            m,w,cert = joint(exe,xs,F(q),boxes,logs,words)
            checks.append(f"def cert{i} : Witness {len(xs)} := {cert}")
            prefix = f"Accept {data} {rat(q)}"
            checks.append(f"#guard decide ({prefix} {m} {w} cert{i})")
            checks.append(f"#guard !decide ({prefix} {m} {w^1} cert{i})")
            checks.append(f"#guard !decide ({prefix} {m^1} {w} cert{i})")
        else:
            s = float.fromhex(words[0])
            w = int(bits(s),16)
            c = cell(s)
            residuals = [(a-F(h),b-F(h)) for a,b in boxes]
            lo,hi = [vector(weights(exe,residuals,[F(q)/z])) for z in (c.lower,c.upper)]
            checks.append(f"abbrev probe{i} (w : ℕ) := Accept {data} {rat(q)} {rat(h)} "
                          f"{logs} {lo} {hi} (some w)")
            checks.append(f"#guard decide (probe{i} {w})")
            checks.append(f"#guard !decide (probe{i} {w^1})")
    replay(f"UnivariateML.Family.{name}", f"UnivariateML.{name}", checks)
