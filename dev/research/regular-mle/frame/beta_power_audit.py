"""Check the moving-beta masks and measure the scoped proof comparison.

The source spans are a reviewed screen, not a proof of safe deletion.
"""
import argparse
from collections import Counter
import csv
import io
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from lean_compression import ROOT, strip

FAMILIES = ROOT / "Families"


def classify(row):
    free = set(row["free"].split("+"))
    if row["family"] == "genbeta":
        assert "scale" in free
        return "oneEdge", "original", {"shape2"}
    assert row["family"] == "nsbeta"
    moving = free & {"min", "max"}
    if len(moving) == 2:
        return "twoEdges", "affine", {"shape1", "shape2"}
    if moving == {"min"}:
        return "oneEdge", "reflect", {"shape1"}
    assert moving == {"max"}
    return "oneEdge", "translate", {"shape2"}


def masks():
    counts = Counter()
    buf = io.StringIO()
    out = csv.writer(buf, lineterminator="\n")
    out.writerow(["record", "family", "free", "kernel", "orientation",
                  "shapes_above_two", "branch"])
    with (HERE / "square-screen.csv").open(newline="") as f:
        for row in csv.DictReader(f):
            if row["family"] not in {"genbeta", "nsbeta"} or row["argument"] != "edge power":
                continue
            kernel, orientation, guard = classify(row)
            branch = "unbounded" if guard.intersection(row["free"].split("+")) else "interior"
            assert branch == row["branch"], row
            out.writerow([row["record"], row["family"], row["free"], kernel,
                          orientation, "+".join(sorted(guard)), branch])
            counts[orientation, branch] += 1
    for key, n in {"original": 4, "translate": 2, "reflect": 2, "affine": 1}.items():
        print(key, counts[key, "interior"], "open,", counts[key, "unbounded"], "unbounded")
        assert counts[key, "interior"] == n
    assert sum(counts.values()) == 20
    return buf.getvalue()


# Start is inclusive, stop exclusive. Preserve the consistency proof, chart
# construction, sample transformations needed by the fit, and reporting.
SPANS = [
    ("NSBetaJointScore", "noncomputable def scoreDeriv ", "end Asymptotics.NSBetaJoint"),
    ("NSBetaJointLocal", "noncomputable def G0 ", "end Asymptotics.NSBetaJoint"),
    ("NSBetaJointLimit", "theorem beta_edge_bound ", "variable {Ω"),
    ("NSBetaJointLimit", "noncomputable def betaSample ", "noncomputable def fitLog "),
    ("NSBetaJointLimit", "theorem upper_dom ", "theorem exists_radius "),
    ("NSBetaJointLimit", "  let h := localData ha hb", "noncomputable def reportedMap "),
    ("GenBetaMovingLimit", "theorem upper_agrees ", "variable {Ω"),
    ("GenBetaMovingLimit", "  let h := localData hp hreg t", "noncomputable def reportedMap "),
]

# These uses rule out counting entire files as savings.
USES = {
    "GenBetaJointSign": ["(localData hp hq 0).integrable_hessian", "upperMeanHessian hp hq"],
    "NSBetaRegularOpposite": ["upperMeanHessian hp hreg", "upperScoreMoments hp hreg"],
    "NSBetaRegularOppositePhysical": ["clearance hp hreg"],
    "GenBetaEndpointGlobal": ["kernel_deriv hp"],
    "NSBetaOneEdgeLocal": ["regularRadius_spec hp hreg"],
    "NSBetaBothGlobal": ["regularRadius_spec ha hb"],
}


def pilot_parts(source):
    """Split the pilot into two independently checkable subsets with shared lemmas."""
    exclusive = {
        "one": {"Bound.lip", "power_margin", "oneEdge", "genbeta", "genbeta_modulus",
                "genbeta_chart", "transformed", "genbeta_regular"},
        "two": {"twoEdges", "nsbeta", "nsbeta_modulus", "nsbeta_chart", "nsbeta_regular"},
    }
    blocks = {"shared": [], "one": [], "two": []}
    outputs = {"one": [], "two": []}
    for paragraph in source.split("\n\n"):
        for group, names in exclusive.items():
            if any(("theorem " + n + " " in paragraph or "def " + n + " " in paragraph)
                   for n in names):
                break
        else:
            group = "shared"
        for line in paragraph.splitlines():
            owner = group
            if line.startswith("#print axioms "):
                name = line.split()[-1]
                owner = next((k for k, v in exclusive.items() if name in v), "shared")
            blocks[owner].append(line)
            for key in outputs:
                if owner in (key, "shared"):
                    outputs[key].append(line)
    return ({k: sum(map(bool, strip("\n".join(v)))) for k, v in blocks.items()},
            {k: "\n".join(v) + "\n" for k, v in outputs.items()})


def counts(emit):
    for module, evidence in USES.items():
        src = (FAMILIES / (module + ".lean")).read_text()
        assert all(s in src for s in evidence), module
    total = Counter()
    used = set()
    for name, start, stop in SPANS:
        lines = list(strip((FAMILIES / (name + ".lean")).read_text()))
        i, = [j for j, line in enumerate(lines) if line.startswith(start)]
        k, = [j for j, line in enumerate(lines) if line.startswith(stop) and j > i]
        new = {(name, j) for j in range(i, k) if lines[j]}
        assert used.isdisjoint(new)
        used.update(new)
        total[name] += len(new)
        print(name, f"{i+1}-{k}", len(new))
    source = (HERE / "BetaPower.lean").read_text()
    pilot = list(strip(source))
    size = sum(map(bool, pilot))
    checks = sum(line.startswith("#print axioms") for line in pilot)
    parts, outputs = pilot_parts(source)
    assert sum(parts.values()) == size
    if emit:
        emit.mkdir(parents=True, exist_ok=True)
        for k, v in outputs.items():
            (emit / f"BetaPower_{k}.lean").write_text(v)
    print("screened", dict(total), "total", len(used))
    print("pilot", size, parts, "including checks", checks)
    print("difference before integration", len(used) - size)
    print("difference charging prior library", len(used) - size - 464)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--emit", type=Path, help="Write the two standalone Lean subsets here")
    args = parser.parse_args()
    target = HERE / "beta-power-masks.csv"
    rows = masks()
    if args.check:
        if target.read_text() != rows:
            raise SystemExit("Review the moving beta masks and regenerate the index.")
    else:
        target.write_text(rows)
    counts(args.emit)
