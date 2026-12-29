"""Check the held Student replay (#162). Run from the repository root."""
import argparse
import csv
import json
import math
from pathlib import Path

import mpmath as mp

mp.mp.dps = 50
ROOT = Path("univariateML-cpp/include/cppunivariate/distributions")
GOLDEN = {f: json.loads((ROOT / f / "golden.json").read_text()) for f in ("lst", "std")}
SKEW = [-3, -2, 0, .2, .5, .8, 1, 1.1, 2, 11]
EXTRA = dict(symmetric=[-5, 5] + [-1, 1]*10, normal=[-1, -1, 1, 1], separated=[-100, 100],
             ties=[-3, 3], wide=[-1e8, -1.2, -.4, .1, .3, .9, 1.7, 1000],
             floor=[-100, -2, -.01, 0, .01, 2, 100], collapse=[0, 0, 1],
             skew=SKEW, reflected=[-v for v in SKEW], precision=[-100, 100])


def loglik(x, mu, scale, df, sd):
    mu, scale, df = map(mp.mpf, (mu, scale, df))
    z = [(v-mu)/scale for v in x]
    if mp.isinf(df):
        return -len(x)*(mp.log(scale)+mp.log(2*mp.pi)/2)-mp.fsum(t*t for t in z)/2
    width = df - (2 if sd else 0)
    c = mp.loggamma((df+1)/2)-mp.loggamma(df/2)-mp.log(mp.pi*width)/2-mp.log(scale)
    return len(x)*c - (df+1)*mp.fsum(mp.log1p(t*t/width) for t in z)/2


def root(family):
    """Independent stationary point at the held golden scale."""
    g = GOLDEN[family]
    sd = family == "std"
    x = list(map(mp.mpf, g["data"]))
    s = mp.mpf(g["estimates"]["sd" if sd else "sigma"])

    def scores(m, v):
        r = v - (2 if sd else 0)
        z = [(y-m)/s for y in x]
        loc = (v+1)*mp.fsum(t/(r+t*t) for t in z)/s
        c = mp.digamma((v+1)/2)-mp.digamma(v/2)-1/r
        shape = len(x)*c + mp.fsum((v+1)*t*t/(r*(r+t*t))-mp.log1p(t*t/r) for t in z)
        return loc, shape/2

    return mp.findroot(scores, (0, 4 if sd else 3))


def read(path):
    with path.open() as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    result = {(r["family"], r["sample"]): r for r in rows}
    assert len(result) == len(rows) == 40
    return result


def check_bindings(folder):
    fits = read(folder / "new-native.tsv")
    with (folder / "binding-old.tsv").open() as a, (folder / "binding-new.tsv").open() as b:
        old, new = (list(csv.DictReader(f, delimiter="\t")) for f in (a, b))
    assert len(old) == len(new) == 16
    for before, after in zip(old, new):
        fit = fits[after["family"], "golden"+after["mask"]]
        assert all(before[k] == after[k] for k in before if k not in ("wall_s", "cpu_s"))
        assert after["outcome"] == "ok" and after["certified"] == fit["certified"]
        assert after["logLik"] == fit["logLik"]
    print("Matched 16 common binding results.")


def check(folder, mode, roots):
    old, new = (read(folder / f"{tag}-{mode}.tsv") for tag in ("old", "new"))
    assert old.keys() == new.keys()
    errors = []
    witnesses = 0
    for key, row in new.items():
        family, case = key
        sd = family == "std"
        diff = [k for k in row if k not in ("wall_s", "cpu_s") and row[k] != old[key][k]]
        assert not diff, (mode, key, diff)
        g = GOLDEN[family]
        x = list(map(mp.mpf, EXTRA.get(case, g["data"])))
        m, s, v, ll = (float(row[k]) for k in ("location", "scale", "df", "logLik"))
        if case.startswith("golden"):
            mask = int(case[6:])
            names = ("mean", "sd", "nu") if sd else ("mu", "sigma", "df")
            assert row["status"] == "0"
            for j, val in enumerate((m, s, v)):
                ref = g["estimates"][names[j]]
                if mask & (1 << j):
                    assert val == ref
                assert abs(val-ref) <= 1e-10*(max(abs(m), s) if j == 0 else ref)
            if mask == 2:
                mr, vr = roots[family]
                assert abs(m-mr) <= 1e-10*s and abs(v-vr) <= 1e-10*v
                assert row["certified"] == ("0" if sd else "1")
                before, after = float(old[key]["wall_s"]), float(row["wall_s"])
                print(f"{mode} {family} held scale  {before:.4f} s -> {after:.4f} s  {before/after:.2f}x")
        if math.isfinite(ll):
            if case == "collapse" and sd:
                expected = -3*mp.log(2)
            else:
                expected = loglik(x, m, s, mp.inf if case == "collapse" else v, sd)
            err = abs(ll-expected)
            assert err < mp.mpf("1e-9"), (key, ll, expected)
            errors.append(float(err))
        for item in row["candidates"].split("|")[1:]:
            model, lo, hi, a, b, *shape = map(float, item.split(","))
            # None is the public family, Norm is 19, Lst is 20 (ordinary scale).
            assert model in (0, 19, 20)
            value = loglik(x, a, b, mp.inf if model == 19 else shape[0], model == 0 and sd)
            assert lo <= value <= hi, (mode, key, item, value)
            witnesses += 1
        if row["maximizers"] != "0":
            points = row["maximizers"].split("|")[1:]
            assert sd and case == "separated" and len(points) == 2
            for point in points:
                fields = list(map(float, point.rstrip(",").split(",")))
                assert all(lo <= val <= hi for val, lo, hi in zip(fields[::3], fields[1::3], fields[2::3]))
                assert abs(loglik(x, *fields[::3], sd)-ll) < 1e-9
    print(f"{mode} matched {len(new)} fits, checked {len(errors)} likelihoods and {witnesses} witnesses, "
          f"max error {max(errors):.4g}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path, nargs="?", default=Path(__file__).with_name(Path(__file__).stem+"-data"))
    folder = parser.parse_args().folder
    roots = {family: root(family) for family in GOLDEN}
    for family, point in roots.items():
        print(family, "held scale root", *[mp.nstr(x, 21) for x in point])
    for mode in ("native", "narrow"):
        check(folder, mode, roots)
    if (folder / "binding-new.tsv").exists():
        check_bindings(folder)
