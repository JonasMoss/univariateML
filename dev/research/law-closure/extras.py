"""Reconcile the extra masks in slices.csv with written global pointwise laws."""
import argparse
import csv
import io
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
EXPECTED = Counter(bbinom=1, fpareto=10, gb2=8, genbeta=1, gev=3, gpd=1,
                   lst=1, nig=12, sstd=1, st=6, tlambda=1)
REGULAR = "root-n Gaussian"
HALF = "root-n projection, face probability tends to 1/2"


def cases(family, held, free):
    """Each case presupposes compatibility with the actual held values."""
    if family in {"gb2", "fpareto"}:
        yield "ordinary", REGULAR, "gb2"
        p, q, t = (f"shape{i}" in free for i in (3, 1, 2))
        if "scale" in free:
            assert not t
            if q:
                yield "transformed gamma", HALF, "gb2"
            if p:
                yield "inverse transformed gamma", HALF, "gb2"
        elif t:
            for law, possible, opposite, shape, side in [
                ("Pareto", q, p, "shape3", "above"),
                ("power", p, q, "shape1", "below"),
            ]:
                if not possible:
                    continue
                if opposite:
                    yield f"{law} at scale", "Poisson comparison, both outcomes", "gb2-scale"
                    yield (f"{law} endpoint {side} scale",
                           "Poisson comparison, exponential shape growth on smooth selection",
                           "gb2-scale")
                else:
                    yield f"{law}, {shape} <= 1", "exact sharp fit, root-n rate score", "gb2-scale"
                    yield f"{law}, {shape} > 1", "smooth win, Poisson width", "gb2-scale"
            if p and q:
                yield "double Pareto", "cube-root smoothing, Gaussian rates", "gb2-scale"
                yield "lognormal", HALF, "gb2-scale"
    elif family == "nig":
        yield "ordinary", REGULAR, "nig"
        if free & {"alpha", "beta"}:
            side = "side, held beta nonzero" if "beta" not in free else "side"
            yield side, "ordinary win asymptotically, n^2 gap scaling", "nig"
        if "alpha" in free:
            law = "Cauchy, held beta zero" if "beta" not in free else "Cauchy"
            yield law, "ordinary win asymptotically, Poisson tails at scale n", "nig"
        if held == "beta":
            yield "normal", HALF, "nig-normal"
        if held == "delta":
            yield "normal", "signed Gaussian, alpha of order n^(3/2)", "nig-normal"
    elif family == "st":
        df = "nu" in free
        yield "finite slant, " + ("df > 1" if df else "df > 0"), REGULAR, "student"
        if df:
            yield "finite slant, df = 1", HALF, "student"
            yield "skew-normal", HALF, "student"
        if "alpha" in free:
            if "xi" in free:
                assert not df
                yield "half-Student", "Poisson comparison, both outcomes", "student"
            elif df:
                yield "half-Student, df > 1", "exact slant, Gaussian df", "student"
                yield "half-Student, df = 1", "exact slant, projected df", "student"
                yield "half-normal", "exact slant, projected reciprocal df", "student"
            else:
                yield "half-Student", "exact slant", "student"
    elif family in {"lst", "sstd"}:
        yield "ordinary", REGULAR, "student"
        if family == "lst":
            yield "normal", HALF, "student"
    elif family == "gev":
        if "xi" in free:
            yield "xi = -1", "eventual exact lower bound", "extremes"
            yield "-1/2 < xi < 1", REGULAR, "extremes"
            yield "xi = 1", HALF, "extremes"
        else:
            yield "xi < -1", "eventually unbounded", "extremes"
            yield "xi = -1", "eventual contact, n-rate exponential", "extremes"
            yield "xi > -1/2", REGULAR, "extremes"
        yield "-1 < xi < -1/2", "n^(-xi) compensated Poisson", "extremes"
        yield "xi = -1/2", "sqrt(n log n) Gaussian", "extremes"
    elif family == "gpd":
        yield "xi < -1", "unbounded", "extremes"
        yield "xi = -1", "maximizing interval, n-rate exponential gaps", "extremes"
        yield "xi > -1", "sample minimum, n-rate exponential", "extremes"
    elif family == "bbinom":
        yield "size >= 0", "eventual exact size", "single"
    elif family == "genbeta":
        yield "ordinary", REGULAR, "single"
    elif family == "tlambda":
        yield "lambda < 1/2", REGULAR, "single"
        yield "lambda = 1/2", "sqrt(n log n) Gaussian", "single"
        yield "1/2 < lambda < 1", "n^lambda compensated Poisson", "single"
        yield "lambda = 1", "exact uniform", "single"
    else:
        raise ValueError(family)


def build():
    with (HERE / "slices.csv").open(newline="") as source:
        masks = [(r["family"], r["held"], r["free"]) for r in csv.DictReader(source)
                 if r["atlas"] == "extra"]
    assert Counter(m[0] for m in masks) == EXPECTED
    assert len({m[:2] for m in masks}) == len(masks) == 45
    rows = []
    for f, held, free in masks:
        for truth, result, chapter in cases(f, held, set(free.split("+"))):
            proof = f"extra-{chapter}.md"
            assert (HERE / proof).is_file(), proof
            rows.append((f, held, free, truth, result, proof))
    assert {r[:3] for r in rows} == set(masks)
    assert len({r[:4] for r in rows}) == len(rows)
    return rows


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    rows = build()
    buf = io.StringIO()
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(["family", "held", "free", "truth", "result", "proof"])
    writer.writerows(rows)
    path = HERE / "extra.csv"
    if parser.parse_args().check:
        if path.read_bytes() != buf.getvalue().encode():
            raise SystemExit(f"Stale {path}, run extras.py")
        guide = (HERE / "README.md").read_text().split("## The 45 extra slices")[1]
        assert f"{len(rows)} cases" in guide
        for group in ("gb2 fpareto", "nig", "st lst sstd", "gev gpd", "bbinom genbeta tlambda"):
            families = group.split()
            masks = sum(EXPECTED[f] for f in families)
            count = sum(r[0] in families for r in rows)
            assert f"| {masks} | {count} |" in guide, group
    else:
        path.write_bytes(buf.getvalue().encode())
    print(f"{sum(EXPECTED.values())} extra masks, {len(rows)} cases",
          dict(Counter(r[0] for r in rows)))
