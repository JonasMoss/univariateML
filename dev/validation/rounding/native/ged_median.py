"""Shape-one GED. Check the entire median interval and common SD."""
from arb_replay import rat, replay
from power_cut import vector
from verifier import decode


def replay_median(rows, lines):
    checks = []
    for (mode,p,h,xs),line in zip(rows,lines,strict=True):
        status,_,*words = line.split()
        if p!=1 or status not in ("certified","interval","overflow"):
            continue
        data = vector(map(rat,xs))
        terms, bad = [], []
        if mode!="mean":
            word = None if status=="overflow" else int(words.pop(),16)
        if mode!="sd":
            order = sorted(range(len(xs)),key=xs.__getitem__)
            perm = vector(map(str,order))
            if status=="overflow":
                a,b = (xs[order[i]] for i in ((len(xs)-1)//2,len(xs)//2))
            else:
                assert len(words)==(2 if status=="interval" else 1)
                a,b = decode(words[0]),decode(words[-1])
                assert (a<b)==(status=="interval")
            terms.append(f"Middle {data} {perm} {rat(a)} {rat(b)}")
            bad.append(f"Middle {data} {perm} {rat(a)} ({rat(b)}+1)")
            if mode=="mean":
                terms.append(f"0 < {rat(h)}")
        else:
            a = h
        if mode!="mean":
            out = "none" if word is None else f"(some {word})"
            terms.append(f"Scale {data} {rat(a)} {out}")
            bad.append(f"Scale {data} {rat(a)} (some {0 if word is None else word^1})")
        checks.append("#guard decide ("+" ∧ ".join(terms)+")")
        checks.extend(f"#guard !decide ({term})" for term in bad)
    replay("UnivariateML.Family.GEDMedianCheck","UnivariateML.GEDMedianCheck",checks)
