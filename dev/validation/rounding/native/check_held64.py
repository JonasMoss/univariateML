"""Binary64 conditional fits with automatic Arb retry."""
import math
import random
import subprocess
import sys
from collections import Counter
from pathlib import Path

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from held import CENTER, PARAMS, REAL, verify
from verifier import bits, decode

FAMILIES = ("weibull","gumbel","frechet","logis","llogis")


def batch(exe, samples):
    lines = []
    for x,f,h in samples:
        held = dict(h)
        mu = held.pop("mu",0.) if f=="frechet" else 0.
        if len(held)!=1 or not held.keys() <= set(PARAMS[f]):
            raise ValueError("expected one held parameter besides the threshold")
        key,value = next(iter(held.items()))
        center = key!=CENTER[f]
        mode = 0 if center else (1 if f in REAL else 2)
        fields = (FAMILIES.index(f),mode,float(value),float(mu),len(x),*map(float,x))
        lines.append(" ".join(map(str,fields)))
    run = subprocess.run([exe],input="\n".join(lines)+"\n",text=True,
                         capture_output=True,check=True)
    for (x,f,h),row in zip(samples,run.stdout.splitlines(),strict=True):
        status,value = row.split()
        if status=="1":
            r = verify(x,f,held=h)
            r["source"] = "arb"
        else:
            free = next(k for k in PARAMS[f] if k not in h)
            fixed = {k:bits(v) for k,v in h.items()}
            if f=="frechet":
                fixed.setdefault("mu",bits(0.))
            r = dict(source="native",family=f,free=free,held=fixed,
                     outcome={"0":"singleton","2":"invalid_input","3":"unbounded"}[status])
            if status=="0":
                r.update(decision="certified",candidate=bits(float.fromhex(value)),
                         candidate_in_domain=True)
        yield r


def fit64(sample,family,*,held,exe="/tmp/held64"):
    return next(batch(exe,[(list(sample),family,held)]))


def check(exe):
    from check_held import cases, TOP, TINY
    data = list(cases())
    samples = [(y,f,h) for _,x,f,h in data for y in (x,x[::-1])]
    results = batch(exe,samples)
    counts = Counter()
    for group,x,f,h in data:
        ref = verify(x,f,held=h)
        for _ in range(2):
            result = next(results)
            counts[group,result["source"]] += 1
            for field in ("outcome","decision","candidate","candidate_in_domain","held","free"):
                assert result[field]==ref[field], (x,f,h,ref,result)
            if result["source"]=="native":
                v = decode(result["candidate"])
                for d in (-math.inf,math.inf):
                    assert verify(x,f,held=h,candidate=math.nextafter(v,d))["decision"]=="excluded"
    assert next(results,None) is None
    for f,names in PARAMS.items():
        for key in names:
            for x in ([],[math.inf],[math.nan],[1.,1.]):
                r = fit64(x,f,held={key:1.},exe=exe)
                assert r["outcome"]==verify(x,f,held={key:1.})["outcome"]
    for x,f,h in [([0.],"weibull",{"scale":1.}), ([1.],"frechet",{"mu":1.,"sigma":1.}),
                  ([1.],"logis",{"scale":0.})]:
        assert fit64(x,f,held=h,exe=exe)["outcome"]=="invalid_input"
    for x,h in [([TOP],{"mu":-TOP,"lambda":1.}),([1.],{"mu":-TINY,"sigma":1.})]:
        assert fit64(x,"frechet",held=h,exe=exe)["decision"]=="out_of_range"
    # Exercise the reduction tree without requiring a full Arb word search.
    rng = random.Random(9011)
    large = []
    for f,names in PARAMS.items():
        x = [rng.uniform(.125,4.) for _ in range(1001)]
        for k in names:
            h = {k:1.125}
            if f=="frechet":
                h["mu"] = -.5
            large.append((x,f,h))
    for (x,f,h),result in zip(large,batch(exe,large),strict=True):
        assert result["source"]=="native"
        v = decode(result["candidate"])
        assert verify(x,f,held=h,candidate=v)["decision"]=="certified"
        counts["large","native"] += 1
    assert counts["ordinary","arb"]==0
    print(counts)


if __name__=="__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/held64")
