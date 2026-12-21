"""Native binary64 logistic checks and Arb retry."""
import math
import random
import subprocess
import sys
from collections import Counter
from fractions import Fraction as Q
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from check_logistic import KEYS, cases, pair
from flint import arb, ctx
from logistic import profile, verify
from profiles import rational
from verifier import bits, cell, decode, logistic_center


def batch(exe, samples, *args):
    lines = [" ".join(map(str, (len(x), *x))) for x in samples]
    rows = subprocess.run([exe, *args], input="\n".join(lines)+"\n", text=True,
                          capture_output=True, check=True).stdout.splitlines()
    for row, _ in zip(rows, lines, strict=True):
        status, *fields = row.split()
        if status != "0":
            yield {"1":"inconclusive", "2":"invalid_input", "3":"unbounded"}[status], None, None
            continue
        a, b, al, da, bl, db = map(float.fromhex, fields)
        bounds = [(Q(h)+Q(l)-Q(d), Q(h)+Q(l)+Q(d))
                  for h,l,d in ((a,al,da), (b,bl,db))]
        yield "certified", (a,b), bounds


def fit64(sample, exe="/tmp/logis64"):
    x = list(map(float, sample))
    outcome, values, _ = next(batch(exe, [x]))
    source = "native"
    if outcome == "inconclusive":
        record = verify(x)
        source = "arb"
        outcome = record.get("decision", record["outcome"])
        if outcome == "certified":
            values = tuple(map(decode, pair(record)))
    result = dict(outcome=outcome, source=source)
    if values is not None:
        result.update(pair=values, in_domain=values[1] > 0)
    return result


def reference(x):
    # Ask for tighter bounds than needed for the binary64 rounding decision.
    with ctx.workprec(192):
        x = sorted(x)
        origin = arb(x[len(x)//2])
        width = arb(x[-1])-arb(x[0])
        y = [(arb(v)-origin)/width for v in x]
        m,s = next(profile(y, {"passes":0}, max_radius=arb(2)**-110))
        center = logistic_center(x)
        bounds = [(rational(b.lower()), rational(b.upper())) for b in (origin+width*m, width*s)]
        if center is not None:
            bounds[0] = (center,center)
        return bounds


def check(exe):
    rng = random.Random(9564)
    corpus = list(cases())
    for n in (*range(7,18), 31,32,33, 127,128,129, 255,256,257):
        for _ in range(20):
            corpus.append(("blocks", [rng.gauss(0.,1.) for _ in range(n)]))
    counts = Counter()
    samples = [y for _,x in corpus for y in (x,x[::-1])]
    results = batch(exe, samples)
    for group, x in corpus:
        ref = None
        for sample in (x,x[::-1]):
            outcome, values, bounds = next(results)
            counts[group, outcome] += 1
            if outcome == "inconclusive":
                result = fit64(sample,exe)
                assert result["source"] == "arb" and result["outcome"] == "certified"
                oracle = verify(sample,method="profile")
                assert oracle["decision"] == "certified"
                assert tuple(map(bits,result["pair"])) == pair(oracle)
                continue
            assert outcome == "certified"
            if ref is None:
                ref = reference(x)
            for key, value, (lo,hi), (l,r) in zip(KEYS, values, bounds, ref):
                assert bits(value) == bits(float(l)) == bits(float(r))
                assert lo <= l <= r <= hi, (x,key,lo,l,r,hi)
                assert cell(value).decide(lo,hi) == "certified"
                for direction in (-math.inf,math.inf):
                    assert cell(math.nextafter(value,direction)).decide(lo,hi) == "excluded"
    assert next(results, None) is None
    for x in ([], [math.inf], [1.,math.nan]):
        assert fit64(x,exe)["outcome"] == "invalid_input"
    assert fit64([2.,2.],exe)["outcome"] == "unbounded"
    for x in ([-1.,0.,math.nextafter(1.,2.)], [-1.,math.ulp(0.),1.], [0.,math.ulp(0.)]):
        result = fit64(x,exe)
        assert result["source"] == "arb" and result["outcome"] == "certified"
        assert result["in_domain"] == (len(x)==3)
    for x in ([-1.,0.,1.], [1.,math.nextafter(1.,2.)]):
        result = fit64(x,exe)
        assert result["source"] == "native" and result["outcome"] == "certified"
    for group in ("ordinary", "large", "blocks"):
        assert counts[group, "inconclusive"] == 0
    print(exe, counts)


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/logis64")
