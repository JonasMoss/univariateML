"""Bitwise comparison against exact rational targets for all 14 native fits."""
import math
import random
import subprocess
import sys
from collections import Counter
from pathlib import Path

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
import exact
import transformed

MODELS = [
    ("norm",None), ("norm","sd"), ("norm","mean"),
    ("hnorm",None), ("hnorm","sigma"), ("hnorm","mu"),
    ("exp",None), ("rayleigh",None), ("laplace","mu"),
    ("pois",None), ("geom",None), ("binom","size"), ("nbinom","size"),
    ("dlaplace","location"),
]
H, M = math.ulp(0.), sys.float_info.max
LOW, HIGH = -2**63, 2**63-1
STATUS = ["certified","inconclusive","invalid_input","unbounded","multiple",
          "unattained","out_of_range"]


def cases():
    rng = random.Random(9100)
    up = math.nextafter(1.,2.)
    for i, (_,key) in enumerate(MODELS):
        yield i,[],1
        if i<9:
            for x in ([0.], [-0.], [1.], [math.nan], [math.inf], [-H,0.],
                      [0.,H], [H,2*H], [1.,up], [up,math.nextafter(up,2.)],
                      [-M,M], [M,M], [M,H,-M], [H,M], [0.,-1.],
                      [math.nextafter(M,0.),M], [-M]*31+[M]*32):
                yield i,x,1 if key in ("sd","sigma") else 0
            if key:
                for fixed in (-M,M,0.,math.inf,math.nan):
                    yield i,[M],fixed
            for _ in range(64):
                def draw():
                    return math.ldexp(rng.uniform(.5,1.),rng.randint(-1073,1024))
                x = [draw() for _ in range(rng.choice([1,2,5,12,45]))]
                if i in (0,1,2,8):
                    x = [v*rng.choice([-1,1]) for v in x]
                yield i,x,(-draw() if key=="mu" else draw())
        else:
            for x in ([0], [1], [-1], [2**53+1,2**53+2], [HIGH]*37, [LOW,HIGH]):
                yield i,x,LOW if i==13 else HIGH
            for _ in range(64):
                x = [rng.randint(LOW if i==13 else 0,HIGH) for _ in range(17)]
                fixed = rng.choice([H,.125,1.,M]) if i==12 else HIGH
                yield i,x,fixed
    # Exact normal sd halfway cases, then overflow and its immediate neighbours.
    yield 0,[-1.,up],0
    yield 0,[-up,math.nextafter(up,2.)],0
    gap = 2.**970
    for v in (math.nextafter(gap,0.),gap,math.nextafter(gap,math.inf)):
        yield 8,[M],-v
        yield 2,[M],-v
    for i in (11,12):
        for size in (-1,0,1):
            for x in ([0],[1],[2]):
                yield i,x,size
    yield 12,[0,1],math.nan
    yield 12,[1],H
    yield 13,[LOW],LOW
    yield 13,[LOW],HIGH
    # Exercise long carry chains, cancellation and order independence.
    ladder = [math.ldexp(1.,e) for e in range(-1074,1024)]
    for i in (0,1,2,8):
        x = ladder+[-v for v in ladder]+[H]
        yield i,x,1
        yield i,x[::-1],1


def check(exe):
    samples = list(cases())
    # Compare the actual integer states before division or rounding.
    grids = [x for i,x,_ in samples if i==0 and x and all(map(math.isfinite,x))]
    lines = ["14 "+str(len(x))+" 0 "+" ".join(float(v).hex() for v in x) for x in grids]
    raw = subprocess.run([exe],input="\n".join(lines)+"\n",text=True,
                         stdout=subprocess.PIPE,check=True)
    for x,row in zip(grids,raw.stdout.splitlines(),strict=True):
        grid = [num*((1<<1074)//den) for num,den in map(float.as_integer_ratio,map(float,x))]
        expected = [sum(grid),sum(v*v for v in grid),sum(grid)**2]
        if [int(v,16) for v in row.split()]!=expected:
            raise AssertionError(("integer mismatch",x[:10]))
    print(len(grids),"exact accumulator triples")
    payload = []
    for i,x,fixed in samples:
        h = str(fixed) if i in (11,13) else float(fixed).hex()
        data = map(str,x) if i>=9 else (float(v).hex() for v in x)
        payload.append(" ".join([str(i),str(len(x)),h,*data]))
    run = subprocess.run([exe],input="\n".join(payload)+"\n",text=True,
                         stdout=subprocess.PIPE,check=True)
    counts = Counter()
    for (i,x,fixed),row in zip(samples,run.stdout.splitlines(),strict=True):
        f,key = MODELS[i]
        engine = transformed if i in (8,13) else exact
        ref = engine.verify(x,f,held={key:fixed} if key else {})
        status = ref.get("decision",ref["outcome"])
        words = [c["candidate"] for c in ref["coefficients"].values()] if status=="certified" else []
        expected = [str(STATUS.index(status)), str(int(ref.get("candidate_in_domain",False))), *words]
        if row.split()!=expected:
            raise AssertionError((i,x[:10],fixed,row,expected))
        counts[status] += 1
        if words and not ref["candidate_in_domain"]:
            counts["outside domain"] += 1
    print(len(samples),counts)


if __name__ == "__main__":
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/exact64")
