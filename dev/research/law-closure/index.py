"""Rebuild the base-law slice index and its companion pointwise review list."""

import argparse
import csv
import io
import itertools
import json
import sys
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "tools"))
from existence_atlas import check_supplement, dossiers

# Preserve the stage in the December 14 comparison, even after a fitter ships.
ORIGINAL_STAGE = {"pgw": "dpqr"}
CHAPTERS = {
    "gb2.md": "gb2 fpareto burr invburr pareto3 pareto4 betapr paralogis invparalogis",
    "beta.md": "beta genbeta nsbeta kumar expweibull pgw",
    "counts.md": "bbinom bnbinom binom nbinom geom hyper nhyper cmb cmp",
    "mixtures.md": "fatigue bhatt emg nig invgauss pig foldnorm sgomp gompertz",
    "shapes.md": "ged sged snorm sstd std lst ht sn st huber tlambda",
    "gamma.md": "gamma invgamma lgamma gengamma trgamma invtrgamma naka dgamma dnorm dweibull dlaplace dunif",
    "elementary.md": "cauchy dblpareto exp frechet gev gpd gumbel hcauchy hnorm invexp invpareto invweibull laplace lgser llogis lnorm logis logitnorm lomax norm pareto pareto2 pois power rayleigh skellam slash triang unif weibull yulesimon zeta",
}


def read(relative):
    with (HERE.parent / relative).open(newline="") as stream:
        return list(csv.DictReader(stream))


def review(family, held, free):
    """Selected additions to named truth rows, conditional on the chapter rules."""
    f, h, u = family, held, free
    if f in ("invgauss", "pig") and "mean" in u:
        yield ("Levy" if f == "invgauss" else "Poisson-Levy", "written", "levy.md")
    if f == "nig" and h == "mu":
        yield ("oriented inverse Gaussian", "covered", "mixtures.md")
    if f == "fatigue" and {"alpha", "beta"} <= u:
        if "mu" in u:
            yield ("normal", "unbounded", "mixtures.md")
        yield ("atom plus scaled chi-square", "weak-only", "mixtures.md")
    if f == "emg" and h != "all free":
        if "lambda" in u:
            yield ("normal", "written", "held.md")
        if "sigma" in u:
            yield ("translated exponential", "written", "held.md")
    if f in ("gb2", "fpareto") and "min" not in u:
        if u == {"scale", "shape2", "shape3"}:
            yield ("inverse transformed gamma and power", "written", "gb2-fits.md")
        if u == {"scale", "shape1", "shape2"}:
            yield ("transformed gamma and Pareto", "written", "gb2-fits.md")
    if f in ("fpareto", "pareto3", "pareto4") and "min" in u:
        b, p, q = "scale" in u, "shape3" in u, "shape1" in u
        t = "shape2" in u or "shape" in u
        if (b or t) and (p or q):
            yield ("finite-threshold limits", "unbounded", "gb2.md")
        if (t and (b or p)) or (p and q):
            yield ("threshold tending to minus infinity", "unbounded", "gb2.md")
    if f == "nsbeta":
        if {"max", "shape2"} <= u:
            yield ("shifted gamma", "unbounded", "beta.md")
        if {"min", "shape1"} <= u:
            yield ("reflected shifted gamma", "unbounded", "beta.md")
        if h == "all free":
            yield ("normal", "unbounded", "beta.md")
    if f == "genbeta":
        if {"scale", "shape2"} <= u:
            yield ("generalized gamma", "unbounded", "beta.md")
        if h == "all free":
            yield ("lognormal and gamma log-distance", "unbounded", "beta.md")
        if h == "shape2":
            yield ("gamma log-distance and power at q>1", "written", "beta-fits.md")
            yield ("gamma log-distance and power at q<1", "unbounded", "beta.md")
        if h == "scale+shape2":
            yield ("power at the same endpoint for q unequal to one", "covered", "beta.md")
        if {"shape1", "shape2", "shape3"} <= u:
            yield ("endpoint atom plus power", "weak-only", "beta.md")
    if f == "pgw" and h in ("scale", "shape"):
        name = "conditional Weibull" if h == "scale" else "power-transformed Gompertz"
        yield (name, "written", "beta.md")
    if (
        (f in ("beta", "nsbeta") and {"shape1", "shape2"} <= u)
        or (f == "kumar" and h == "all free")
        or (f == "genbeta" and "shape2" in u and u & {"shape1", "shape3"})
    ):
        yield ("two endpoint atoms", "weak-only", "beta.md")
    if f == "logitnorm" and "sigma" in u:
        yield ("Bernoulli endpoints", "weak-only", "elementary.md")
    if f == "pareto2" and h == "all free":
        yield ("shifted exponential", "unbounded", "elementary.md")
    if f == "dblpareto" and "scale" not in u:
        if "left_rate" in u:
            yield ("Pareto", "written", "elementary.md")
        if "right_rate" in u:
            yield ("power", "written", "elementary.md")
    if f == "triang" and "c" not in u:
        yield ("mode on a compatible endpoint", "written", "elementary.md")
    if f == "bbinom" and h == "all free":
        yield ("finite binomial at size at least two", "written", "counts.md")
    if f == "cmb" and "size" in u:
        if h == "all free":
            yield ("positive-dispersion CMP at unbounded design", "written", "cmb-free.md")
        source = "counts.md"
        if "nu" in u:
            source = "cmb-free.md" if "prob" in u else "cmb-held.md"
        yield ("compatible geometric at unbounded design", "written", source)
    if f == "sged" and "sd" not in u and "nu" in u:
        yield ("fixed-width uniform", "written", "sged-fits.md")
    if f == "sstd" and h == "all free":
        yield ("two-piece normal", "covered", "shapes.md")
    if h == "all free":
        return
    if f == "snorm" and "xi" in u:
        yield ("half-normal via SGED at power two", "written", "snorm-fits.md")
    # With fixed location the half comparison is pointwise in every observation.
    # With free location ST falls within the earlier moving-endpoint result.
    radial = ("written", "held.md")
    if "xi" in u:
        radial = ("covered" if f == "st" else "written", "slant-fits.md")
    if f == "sn" and "alpha" in u:
        yield ("half-normal", *radial)
    if f == "st":
        if "nu" in u:
            yield ("skew normal", "written", "st-normal.md")
        if "alpha" in u:
            yield ("half-Student", *radial)
        if {"alpha", "nu"} <= u:
            yield ("half-normal", *radial)
    if (f == "std" and "nu" in u) or (f == "lst" and "df" in u):
        yield ("normal", "written", "held.md")
    if f == "ht" and "nu" in u:
        yield ("half-normal", "covered", "shapes.md")
    if f == "huber" and "epsilon" in u:
        yield ("normal", "written", "held.md")
        if "sigma" in u:
            yield ("Laplace", "written", "held.md")


def build():
    chapters = {}
    for chapter, names in CHAPTERS.items():
        assert (HERE / chapter).is_file()
        for name in names.split():
            assert name not in chapters, name
            chapters[name] = chapter
    catalogue = {path.parent.name: meta for path, meta, _ in dossiers()}
    assert len(chapters) == 88
    check_supplement(catalogue, set(chapters), read("existence-atlas/supplement.csv"))
    atlas = {}
    for row in read("existence-atlas/atlas.csv"):
        if row["free"]:
            key = row["family"], row["held"]
            assert key not in atlas, key
            atlas[key] = row
    points = read("asymptotics-coverage/coverage.csv")
    counts = Counter((r["family"], r["regime"]) for r in points)
    assert len(atlas) == 451 and atlas.keys() == counts.keys()
    for row in points:
        assert atlas[row["family"], row["regime"]]["free"] == row["free"]
    slices, additions = [], []
    for f in sorted(chapters):
        data = catalogue[f]
        assert data["id"] == f
        keys = [p["name"] for p in data["params"]]
        assert len(set(keys)) == len(keys)
        for n in range(len(keys)):
            for fixed in itertools.combinations(sorted(keys), n):
                h = "+".join(fixed) or "all free"
                u = set(keys).difference(fixed)
                free = "+".join(sorted(u))
                row = atlas.get((f, h))
                if row:
                    assert free == row["free"] and set(keys) == set(json.loads(row["domains"]))
                slices.append((f, h, free, data["support"]["type"], chapters[f],
                               ORIGINAL_STAGE.get(f, row["stage"]) if row else "extra", counts[f, h]))
                if row:
                    for law, status, source in review(f, h, u):
                        assert (HERE / source).is_file()
                        additions.append((f, h, law, status, source))
    assert len(slices) == 496 and sum(s[-1] for s in slices) == len(points) == 1049
    assert len({row[:3] for row in additions}) == len(additions) == 123
    assert {row[3] for row in additions} == {"written", "covered", "weak-only", "unbounded"}
    return slices, additions


def save(name, header, rows, check):
    buf = io.StringIO()
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(header.split())
    writer.writerows(rows)
    path = HERE / name
    if check:
        if path.read_bytes() != buf.getvalue().encode():
            raise SystemExit(f"Stale {path}, run index.py")
    else:
        path.write_bytes(buf.getvalue().encode())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    check = parser.parse_args().check
    slices, additions = build()
    if check:
        guide = (HERE / "README.md").read_text()
        for status, count in Counter(s[-2] for s in additions).items():
            assert f"| `{status}` | {count} |" in guide, status
        for chapter, names in CHAPTERS.items():
            count = sum(s[4] == chapter for s in slices)
            assert f"]({chapter}) | {len(names.split())} | {count} |" in guide, chapter
    save("slices.csv", "family held free support chapter atlas pointwise_rows", slices, check)
    save("review.csv", "family held case status chapter", additions, check)
    print("Slices by atlas stage", dict(Counter(s[-2] for s in slices)))
    print("Review entries by status", dict(Counter(s[-2] for s in additions)))
