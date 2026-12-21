"""Binary64 pilot. Run in this directory with python-flint available."""
import json
import math
import random
import subprocess
import sys
from collections import Counter
from fractions import Fraction as Q
from pathlib import Path

from flint import arb, ctx

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from profiles import NAMES, PRECISIONS, verify
from verifier import bits, cell, decode

FAMILIES = ("weibull", "gumbel", "frechet")
CANCEL = [-0.5943855662495896, 0.4056144337504104, 1.4056144337504104]


def batch(exe, cases):
    lines = [" ".join(map(str, (FAMILIES.index(f), mu, len(x), *x))) for f, mu, x in cases]
    run = subprocess.run([exe, "binary64"], input="\n".join(lines)+"\n",
                         text=True, capture_output=True, check=True)
    rows = run.stdout.splitlines()
    if len(rows) != len(cases):
        raise RuntimeError("missing native results")
    for row in rows:
        status, *fields = row.split()
        a, b, al, da, bl, db = map(float.fromhex, fields)
        if int(status) == 0:
            bounds = [(Q(h)+Q(l)-Q(d), Q(h)+Q(l)+Q(d))
                      for h, l, d in ((a, al, da), (b, bl, db))]
            yield "certified", (a,b), bounds
        else:
            yield {1:"inconclusive", 2:"invalid_input", 3:"unbounded"}[int(status)], None, None


def reference(case):
    f, mu, x = case
    r = verify(x, f, mu=mu, precisions=PRECISIONS[1:])
    if r.get("decision") != "certified":
        return r.get("decision", r["outcome"]), None, None
    checks = [r["coefficients"][name] for name in NAMES[f]]
    return ("certified", tuple(decode(c["candidate"]) for c in checks),
            [tuple(map(Q, c["bounds"])) for c in checks])


def fit64(family, sample, mu=0., exe="/tmp/cr64"):
    """Use the native candidate when certified. Retry unresolved fits with Arb."""
    x = list(map(float, sample))
    mu = float(mu)
    if not all(map(math.isfinite, x)) or not math.isfinite(mu):
        return dict(outcome="invalid_input")
    case = family, mu, x
    outcome, pair, _ = next(batch(exe, [case]))
    source = "native"
    if outcome == "inconclusive":
        outcome, pair, _ = reference(case)
        source = "arb"
    result = dict(outcome=outcome, source=source)
    if pair is not None:
        result.update(pair=pair, in_domain=pair[1] > 0 and (family=="gumbel" or pair[0] > 0))
    return result


def corpus():
    rng = random.Random(9464)
    for f in FAMILIES:
        mu = -.5 if f == "frechet" else 0.
        for i in range(400):
            n = (3, 10, 32, 100)[i % 4]
            x = [rng.gauss(0., 1.) for _ in range(n)]
            if f != "gumbel":
                x = [mu + math.exp(z) for z in x]
            yield "ordinary", (f, mu, x)
        for n in (1000, 10000):
            yield "large", (f, mu, [rng.uniform(.125, 4.) for _ in range(n)])
        tiny, top = math.ulp(0.), sys.float_info.max
        for x in ([1., math.nextafter(1.,2.)], [1.]*200+[2.], [1.]+[2.]*200,
                  [tiny, 2*tiny], [tiny, top], [top/2, top], [tiny, 1., top]):
            yield "edge", (f, 0., x)
        for i in range(80):
            power = (10, 100, 199, 1000)[i%4]
            x = [2**rng.uniform(-power, power) for _ in range(8)]
            yield "edge", (f, 0., x)
    yield "edge", ("frechet", -2.**60, [1., 2.])
    yield "edge", ("frechet", -top, [1., 2.])
    yield "edge", ("frechet", -top, [top/2, top])
    yield "edge", ("frechet", math.nextafter(1.,0.), [1., math.nextafter(1.,2.), 3.])
    yield "edge", ("gumbel", 0., [-top, top])
    yield "edge", ("gumbel", 0., CANCEL)


def check_kernels(exe):
    """Probe table changes and both sides of the small-increment switch."""
    rng = random.Random(6401)
    probes = []
    for j in range(128):
        for x in (j/128, (j+.5)/128, .003):
            for toward in (0., math.inf):
                a = math.nextafter(x, toward) if x else (0. if toward == 0. else 2.**-252)
                b = math.nextafter((j+.5)*math.log(2)/128, toward)
                probes.append((a, 1., b))
    for _ in range(4000):
        probes.append((2**rng.uniform(-252,201), 2**rng.uniform(-252,201),
                       rng.uniform(-300,300)))
    lines = [" ".join(map(str,row)) for row in probes]
    run = subprocess.run([exe,"kernels64"], input="\n".join(lines)+"\n",
                         text=True, capture_output=True, check=True)
    rows = run.stdout.splitlines()
    assert len(rows) == len(probes)
    with ctx.workprec(192):
        for (gap, base, x), row in zip(probes, rows):
            lh, ll, eh, el = map(float.fromhex, row.split())
            l, e = (arb(gap)/base).log1p(), arb(x).exp()
            assert abs(arb(lh)+ll-l) <= abs(l)*arb("4e-27"), (gap,base,row)
            assert abs(arb(eh)+el-e) <= e*arb("1e-26"), (x,row)
    print(len(rows), "paired kernel checks")


def check_boundaries(exe):
    """Exercise all tail masks, small log increments and reduction splits."""
    rng = random.Random(9477)
    cases = []
    for family in FAMILIES:
        mu = -1. if family == "frechet" else 0.
        for n in (*range(7, 25), *range(121, 138), 255, 256, 257, 513, 1025):
            # Put different log branches in the same eight-wide group.
            x = [rng.choice([1., math.nextafter(1., 2.), 1.003, 2., 2.001,
                             rng.uniform(1., 2.)]) + mu for _ in range(n)]
            x[0], x[-1] = 1.+mu, 2.001+mu
            cases.append((family, mu, x))
    for case, (status, pair, bounds) in zip(cases, batch(exe, cases)):
        expected, ref, intervals = reference(case)
        assert status == expected == "certified", case
        assert tuple(map(bits, pair)) == tuple(map(bits, ref)), case
        for (lo, hi), (l, r) in zip(bounds, intervals):
            assert lo <= l <= r <= hi, case
    print(len(cases), "lane and reduction boundary checks")


def check(exe):
    check_kernels(exe)
    check_boundaries(exe)
    groups, cases = zip(*corpus())
    results = Counter()
    neighbours = 0
    reverse_cases = [(f, mu, x[::-1]) for f, mu, x in cases]
    for group, case, native, reverse in zip(groups, cases, batch(exe, cases),
                                            batch(exe, reverse_cases)):
        f, mu, x = case
        outcome, pair, bounds = native
        expected, true_pair, intervals = reference(case)
        try:
            if reverse[0] == "certified":
                assert expected == "certified"
                assert tuple(map(bits, reverse[1])) == tuple(map(bits, true_pair))
            else:
                assert reverse[0] == "inconclusive"
            if outcome == "certified":
                assert expected == "certified"
                assert tuple(map(bits, pair)) == tuple(map(bits, true_pair))
                for z, (lo,hi), (l,r) in zip(pair,bounds,intervals):
                    assert lo <= l <= r <= hi
                    assert cell(z).decide(lo,hi) == "certified"
                    for direction in (-math.inf, math.inf):
                        assert cell(math.nextafter(z, direction)).decide(lo,hi) == "excluded"
                        neighbours += 1
                results[group, f, "native"] += 1
            else:
                assert outcome == "inconclusive" and expected in ("certified", "out_of_range")
                results[group, f, expected] += 1
                print(json.dumps(dict(family=f, mu=mu, x=x, fallback=expected)), file=sys.stderr)
        except AssertionError:
            print(case, native, expected, true_pair, intervals, file=sys.stderr)
            raise
    bad = [("weibull",0.,[]), ("frechet",1.,[1.,2.]), ("gumbel",0.,[2.,2.])]
    assert [r[0] for r in batch(exe,bad)] == ["invalid_input","invalid_input","unbounded"]
    # The smallest subnormal gap is outside the native log kernel's domain.
    sub = fit64("frechet", [0., math.ulp(0.)], -1., exe)
    assert sub == dict(source="arb", outcome="out_of_range"), sub
    assert fit64("gumbel", CANCEL, exe=exe)["source"] == "arb"
    assert fit64("weibull", [1.,2.,3.], exe=exe)["source"] == "native"
    for key in sorted(results):
        print(*key, results[key])
    print(neighbours, "incorrect adjacent proposals excluded")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/cr64")
