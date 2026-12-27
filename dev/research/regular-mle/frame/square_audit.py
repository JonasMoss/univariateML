"""Index written modulus checks in square.md, preserving the original guards."""
import argparse
import csv
import io
import subprocess
import sys
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
BASE = "22bbed24d"


def argument(row):
    route = row["original_route"]
    free = set(row["free"].split("+"))
    family = row["family"]
    if route == "M":
        return "fiber norm"
    if route == "Q":
        return "quantile tails"
    if route == "J" and family in {"ged", "sged"}:
        return "knot power"
    if route == "B" and ((family == "genbeta" and "scale" in free)
                         or (family == "nsbeta" and free & {"min", "max"})):
        return "edge power"
    if route == "P" and "min" in free:
        return "edge power"
    if route in {"B", "D", "E", "J", "L", "P", "T", "W"}:
        return "Lipschitz pieces"
    raise ValueError(row)


def render():
    buf = io.StringIO()
    cols = ["group", "family", "held", "free", "point", "original_route",
            "branch", "conditions", "scope", "c1"]
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(["record", *cols, "argument"])
    counts = Counter()
    families = set()
    history = Counter()
    with (HERE / "settings.csv").open(newline="") as source:
        for i, row in enumerate(csv.DictReader(source), 2):
            method = "unassessed"
            if row["branch"] != "outside":
                method = argument(row)
            counts[method, row["branch"]] += 1
            if row["branch"].startswith("interior"):
                families.add(row["family"])
                history[row["c1"]] += 1
            writer.writerow([i, *(row[c] for c in cols), method])
    for method in sorted({m for m, _ in counts}):
        sub = {k: n for (m, k), n in counts.items() if m == method}
        print(method, sum(sub.values()), sub)
    print("Open branches", sum(history.values()), "families", len(families), history)
    return buf.getvalue()


def comparison():
    """Use the current pilot's parent revision, independently of the older ledger."""
    sys.path.insert(0, str(HERE.parent))
    from lean_compression import ROOT, strip
    repo = ROOT.parents[2]
    library = [ROOT / "Intrinsic" / (n + ".lean") for n in (
        "ChartGaussian", "Oscillation", "ParameterChart", "Pointwise", "RegularChart",
        "PowerFeature", "SquareModulus", "Efficiency")]
    library.append(ROOT.parent / "Asymptotics.lean")
    files = {"library": library, "pilot": [HERE / "Power.lean", HERE / "GedEfficiency.lean"],
             "checks": [HERE / "CheckEfficiency.lean", HERE / "CheckSquare.lean"]}
    for group, paths in files.items():
        delta = 0
        for path in paths:
            old = ""
            if path.stem not in {"SquareModulus", "CheckSquare"}:
                old = subprocess.check_output(
                    ["git", "show", f"{BASE}:{path.relative_to(repo)}"], cwd=repo, text=True)
            current = path.read_text()
            if path.stem == "GedEfficiency":
                def statement(source):
                    start = source.index("theorem intrinsic_location_mle_limit")
                    return source[start:source.index(":= by", start)]
                assert statement(old) == statement(current), "GED theorem statement changed"
            a, b = (sum(map(bool, strip(text))) for text in (old, current))
            print(path.stem, a, b, f"{b - a:+d}")
            delta += b - a
        print(group, "change", f"{delta:+d}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--counts", action="store_true", help=f"Compare Lean sources with {BASE}")
    options = parser.parse_args()
    target = HERE / "square-screen.csv"
    result = render()
    if options.check:
        if result != target.read_text():
            raise SystemExit("Review changed settings and update the modulus index.")
    else:
        target.write_text(result)
    if options.counts:
        comparison()
