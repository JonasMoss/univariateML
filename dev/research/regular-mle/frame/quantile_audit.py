"""Reproduce the FKML source and coordinate counts in quantiles.md.

The grouping is a mathematical review. This script counts source, not savings.
"""
import csv
import io
import re
import sys
from collections import Counter, defaultdict
from itertools import combinations
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from lean_compression import ROOT, strip

GROUPS = {
    "score": "Location Scale Shape Information",
    "expansion": "Central Tail Taylor Inverse Remainder Expansion Flux Bartlett",
    "localization": "Window Upper Localize",
    "interface": "Likelihood Global Cone MLE",
}
STEM = "FKMLRegular"


def source_rows():
    paths = {p.stem: p for p in (ROOT / "Families").glob(STEM + "*.lean")}
    groups = {STEM + s: k for k, names in GROUPS.items() for s in names.split()}
    assert paths.keys() == groups.keys(), set(paths) ^ set(groups)
    users = defaultdict(set)
    pattern = re.compile(r"(?m)^(?:public |private )?import (?:all )?Asymptotics\.Families\.(FKMLRegular\w+)\b")
    for p in ROOT.rglob("*.lean"):
        source = p.read_text()
        if STEM not in source:
            continue
        for name in pattern.findall("\n".join(strip(source))):
            users[name].add(str(p.relative_to(ROOT).with_suffix("")))
    counts = Counter()
    for name in sorted(paths):
        source = paths[name].read_text()
        code = sum(bool(line.strip()) for line in strip(source))
        group = groups[name]
        counts[group] += code
        yield [name, group, len(source.splitlines()), code, " ".join(sorted(users[name]))]
    print("FKMLRegular code lines", dict(counts), "total", sum(counts.values()))


def mask_rows():
    sides = [(), ("a",), ("b",), ("a", "b")]
    counts = Counter()
    for n in range(1, 5):
        for free in combinations(["mu", "sigma", "a", "b"], n):
            results = []
            for fast in sides:
                # An ordinary hold fixes a fast endpoint throughout the
                # restricted model exactly when all three inputs are held.
                moving = [s for s in fast if set(free) & {"mu", "sigma", s}]
                counts[fast] += not moving
                results.append("moving " + "+".join(moving) if moving else "regular")
            yield ["+".join(free), *results]
    print("Regular masks by fast sides", dict(counts))


def output(filename, header, rows):
    buf = io.StringIO()
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    path = HERE / filename
    if "--check" in sys.argv:
        if path.read_text() != buf.getvalue():
            raise SystemExit(f"Review changed counts in {filename}")
    else:
        path.write_text(buf.getvalue())


if __name__ == "__main__":
    output("quantile-sources.csv", ["module", "group", "physical", "code", "direct_users"], source_rows())
    output("quantile-masks.csv", ["free", "neither_fast", "left_fast", "right_fast", "both_fast"], mask_rows())
    with (HERE / "settings.csv").open() as f:
        inventory = list(csv.DictReader(f))
    assert [(i, x["family"]) for i, x in enumerate(inventory, 2)
            if x["family"] in {"gev", "gpd", "tlambda"} and x["group"][0] != "X"] == [
                (i, "gev" if i < 296 else "gpd" if i < 299 else "tlambda") for i in range(292, 305)]
