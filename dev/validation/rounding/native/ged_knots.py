"""Subunit GED locations, reflected ties and shape-half standard deviations."""
from fractions import Fraction as Q
from math import isqrt

from arb_replay import rat, replay
from power_cut import proposals, vector
from verifier import decode


def root_box(d):
    # Every positive binary64 difference is at least 2^-1074.
    unit = 1 << 1200
    lo = isqrt(int(d * unit**2))
    return f"⟨{rat(Q(lo,unit))},{rat(Q(lo+1,unit))}⟩"


def evidence(exe, checks, tag, xs, p, u):
    # Equal distances, in particular both orientations of each pair,
    # share one proposal. Lean rechecks its argument at every use.
    distances = sorted({abs(x-y) for x in xs for y in xs if x != y})
    balls = proposals(exe, [("power", d/u, Q(p)) for d in distances])
    names = {Q(0): "none"}
    for j,(d,ball) in enumerate(zip(distances, balls, strict=True)):
        name = f"power{tag}_{j}"
        checks.append(f"def {name} : UnivariateML.Generic.ArbReplay.PowerBall := {ball}")
        names[d] = "some " + name
    matrix = vector(vector(names[abs(x-y)] for y in xs) for x in xs)
    checks.append(f"def evidence{tag} : Evidence {len(xs)} := {matrix}")
    return f"evidence{tag}"


def replay_knots(exe, rows, lines):
    checks = []
    full = partial = 0
    for i,((mode,p,h,sample),line) in enumerate(zip(rows,lines,strict=True)):
        status,_,*words = line.split()
        if not 0 < p < 1 or status not in ("certified","multiple"):
            continue
        if mode=="sd" and p!=.5:
            continue
        xs = list(map(Q,sample))
        data = vector(map(rat,xs))
        if mode!="mean":
            w = int(words.pop(),16)
        if mode=="sd":
            a = Q(h)
            call = f"Scale {data} {rat(a)}"
        else:
            assert len(words)==(2 if status=="multiple" else 1)
            a,b = Q(decode(words[0])),Q(decode(words[-1]))
            assert (a<b)==(status=="multiple")
            order = sorted(range(len(xs)),key=xs.__getitem__)
            perm = range(len(xs)) if a==b else dict(zip(order,reversed(order)))
            r = vector(str(perm[j]) for j in range(len(xs)))
            u = max(map(abs,xs)) or Q(1)
            e = evidence(exe, checks, i, xs, p, u)
            prefix = f"Accept {data} {rat(p)} {rat(h if mode=='mean' else 1)}"
            args = f"{rat(a)} {rat(b)} {rat(u)} {r} {e}"
            # Drop a tied winner, or change the reported location.
            wrong = a if a<b else max(xs)+1
            checks.append(f"#guard !decide ({prefix} {rat(a)} {rat(wrong)} {rat(u)} {r} {e})")
            if mode=="mean" or p!=.5:
                checks.append(f"#guard decide ({prefix} {args})")
                if mode=="mean":
                    full += 1
                else:
                    assert min(xs)!=max(xs)
                    partial += 1
                continue
            call = f"Joint {data} {args}"
        z = vector(root_box(abs(x-a)) for x in xs)
        checks.append(f"#guard decide ({call} {z} (some {w}))")
        checks.append(f"#guard !decide (Scale {data} {rat(a)} {z} (some {w^1}))")
        full += 1
    if checks:
        print("Subunit GED:",full,"full outcomes,",partial,"joint locations only")
        replay("UnivariateML.Family.GEDHalfCheck",
               "UnivariateML.GEDKnotCheck UnivariateML.GEDHalfCheck",checks)
