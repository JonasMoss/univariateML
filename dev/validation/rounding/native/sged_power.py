"""Lean replay of fixed-skew mean and joint fits above shape one."""
from fractions import Fraction as Q
from math import nextafter, pi
import subprocess
import sys

from mpmath import mp

from check_skewged64 import cases, real
from arb_replay import rat, replay
from gamma_ratio import ratio
from gengamma_profile import logarithms
from power_cut import vector, proposals
from verifier import bits


def box(pair):
    return f"⟨{rat(pair[0])},{rat(pair[1])}⟩"


def enclose(y, precision):
    unit = Q(2)**(int(mp.floor(mp.log(abs(y), 2))) - precision)
    m = int(mp.floor(y/real(unit)))
    return (m-1)*unit, (m+2)*unit


def gamma_box(exe, p, j, y):
    bounds = enclose(y, 78)
    gamma, _, _ = ratio(exe, 1/p, j/p)
    _, logs = logarithms(exe, bounds)
    return (f"(let l : Fin 2 → UnivariateML.Generic.ArbReplay.LogBall := {logs}; "
            f"⟨{box(bounds)},{gamma},l 0,l 1⟩)")


def witness(exe, xs, p, w):
    a, b = real(p), real(w)
    x = list(map(real, xs))
    lo, hi = min(x), max(x)
    for _ in range(160):
        m = (lo+hi)/2
        slope = mp.fsum((m-y)**(a-1)/b**a if y < m else
                        -(y-m)**(a-1)/(1-b)**a for y in x)
        if slope > 0:
            hi = m
        else:
            lo = m
    m = (lo+hi)/2
    loss = mp.fsum((abs(y-m)/(b if y < m else 1-b))**a for y in x)
    width = enclose((a*loss/len(x))**(1/a), 78)
    # Dyadic center and symmetric probes. Only their loss comparisons
    # enter Lean, so the numerical bisection need not be trusted.
    unit = Q(2)**(int(mp.floor(mp.log(max(x)-min(x),2))) - 70)
    c = int(mp.nint(m/real(unit)*64))*unit/64
    queries = [("power", abs(y-q)/(w if y < q else 1-w), p)
               for q in (c-unit, c, c+unit) for y in xs]
    powers = proposals(exe, queries + [("power", z, p) for z in width])
    n = len(x)
    terms = [vector(powers[j*n:(j+1)*n]) for j in range(3)]
    bracket = f"⟨{box((c-unit,c+unit))},{','.join(terms)}⟩"
    scale = f"⟨{box(width)},{powers[-2]},{powers[-1]}⟩"
    f = mp.gamma(2/a)/mp.gamma(1/a)
    g = mp.gamma(3/a)/mp.gamma(1/a)
    sd = mp.sqrt(g*(b**3+(1-b)**3)-(f*(1-2*b))**2)
    moments = f"⟨{gamma_box(exe,p,2,f)},{gamma_box(exe,p,3,g)},{box(enclose(sd,70))}⟩"
    return bracket, scale, moments


def check(native, exe, rows, tamper=False):
    lines = [" ".join([op, str(shape), *(float(y).hex() for y in (skew,s,*xs))])
             for op, shape, skew, s, xs in rows]
    output = subprocess.check_output([native], text=True, input="\n".join(lines)+"\n")
    checks, cache = [], {}
    for i,(row,line) in enumerate(zip(rows,output.splitlines(),strict=True)):
        op, shape, skew, s, sample = row
        status,domain,interval,*words = line.split()
        assert (status,domain,interval) == ("certified","1","0"), (row,line)
        p = Q(2 if shape == "N" else shape)
        w = 1/(1+Q(skew)**2)
        xs = tuple(map(Q,sample))
        if (xs,p,w) not in cache:
            bracket, scale, moments = witness(exe,xs,p,w)
            checks += [f"def b{i} : Bracket {len(xs)} := {bracket}",
                       f"def t{i} : Width := {scale}", f"def g{i} : Moments := {moments}"]
            cache[xs,p,w] = i
        j = cache[xs,p,w]
        args = f"{vector(map(rat,xs))} {rat(p)} {rat(w)}"
        u, *rest = [int(bits(float.fromhex(word)),16) for word in words]
        if op == "m":
            assert not rest
            call = f"Held {args} {rat(s)} b{j} g{j}"
            checks += [f"#guard decide ({call} {u})", f"#guard !decide ({call} {u^1})"]
        else:
            v, = rest
            call = f"Joint {args} b{j} g{j} t{j}"
            checks += [f"#guard decide ({call} {u} {v})",
                       f"#guard !decide ({call} {u^1} {v})",
                       f"#guard !decide ({call} {u} {v^1})"]
        if tamper and op == "j":
            # A duplicated outer probe, an impossible spread and a swapped
            # width witness must fail even with unchanged native words.
            checks += [
                f"#guard !decide (Good {args} {{ b{j} with l := b{j}.c }})",
                f"#guard !decide (Moments.OK {rat(p)} {rat(w)} {{ g{j} with sd := ⟨0,0⟩ }})",
                f"#guard !decide (Width.OK {rat(p)} b{j} {{ t{j} with l := t{j}.r }})",
            ]
    replay("UnivariateML.Family.SGEDPowerCheck", "UnivariateML.SGEDPowerCheck", checks)


if __name__ == "__main__":
    mp.prec = 320
    if "--stress" in sys.argv:
        rows = [(op,p,r,u,[y*u for y in sample]) for p,r,u,sample in [
            ("N", 1.5, 1., [1.,nextafter(1.,2.)]),
            (3., 1.5, 1., [1.,nextafter(1.,2.)]),
            (pi, .7, 2.**-80, [-2.,1.,4.]),
            (nextafter(2.,1.), 2., 2.**80, [1.,2.,3.]),
            (nextafter(2.,3.), .5, 1., [-3.,-3.,1.,7.])]
            for op in "mj"]
    elif "--campaign" in sys.argv:
        rows = [row for row in cases(True) if row[0] in "mj"]
    else:
        rows = [(op,p,r,1.,x) for p,r,x in [
            ("N",2.,[1,2,3]), (1.5,2.,[-1,0,1,2]),
            (1.25,.5,[-3,-3,2,4]), (3.,1.5,[1,2,7]), (4.,.75,[-6,0,2])]
            for op in "mj"]
    for start in range(0,len(rows),10):
        check(sys.argv[1],sys.argv[2],rows[start:start+10], "--stress" in sys.argv)
