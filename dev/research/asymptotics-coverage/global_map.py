"""Build the pointwise global verdicts. Run with --check to compare the saved CSV."""
import argparse
import csv
import hashlib
import io
import re
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
PARETO = {"pareto3", "pareto4", "fpareto"}
BETA = {"genbeta", "nsbeta"}
# New keys require review, especially inherited law and incompatibility decisions.
REVIEWED_KEYS = "cc6883a3317dcea0a8be406da2acb8c1dec8f7d170d30095bad0c82b1249c218"


def read_csv(path):
    with path.open(newline="", encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def edge(f, free, point):
    """Classify the domain of the optimization independently of the local law."""
    if f in PARETO:
        shape = {"pareto3": {"shape"}, "pareto4": {"shape2"},
                 "fpareto": {"shape2", "shape3"}}[f]
        if shape & free:
            return "unbounded", "pareto.md", "A free lower exponent permits a spike."
        if {"scale", "shape1"} <= free:
            return "unbounded", "pareto.md", "Simultaneous scale and upper-shape collapse."
        source = "pareto.md"
    else:
        source = "beta.md"
        pairs = [("scale", "shape2")] if f == "genbeta" else [
            ("min", "shape1"), ("max", "shape2")]
        if any({end, shape} <= free for end, shape in pairs):
            return "unbounded", source, "A moving endpoint has its own shape free."
    if point == "0<edge exponent <1":
        return "unbounded", source, "Subunit contact."
    endpoint_only = ((f in PARETO and free == {"min"}) or
                     (f == "genbeta" and free == {"scale"}) or
                     (f == "nsbeta" and free in ({"min"}, {"max"})))
    if point in {"edge exponent =1", "shape2=1"}:
        if endpoint_only and f != "genbeta":
            return "law", "", "Unique inclusive endpoint fit and n-rate exponential inward error."
        if f == "nsbeta" and free == {"min", "max"}:
            return "law", "", "Inclusive contact and independent opposite endpoint limit, including two contacts."
        if f == "nsbeta" and free in ({"min", "shape2"}, {"max", "shape1"}):
            return "law", "", "Inclusive endpoint and full-sample opposite shape. Independent exponential and Gaussian limits."
        if f in {"pareto3", "pareto4", "fpareto"} and free in ({"min", "scale"}, {"min", "shape1"}):
            return "law", "", "Inclusive minimum and full-sample nuisance fit. Independent exponential and Gaussian limits."
        if f == "genbeta" and "scale" in free and "shape2" not in free:
            return "law", "", "Inclusive contact. Only the product is identified if both factors vary."
        return "law", source, "Exact contact. Use the full sample and identify aliases."
    if point in {"edge exponent >2", "edge exponent =2", "1<edge exponent <2"}:
        if endpoint_only:
            return "law", "", "Global fit with only one endpoint free and all shapes held."
        if f in PARETO and free == {"min", "scale"}:
            return "law", "", "Global joint threshold and scale fit with all shapes held."
        if f in {"fpareto", "pareto4"} and free == {"min", "shape1"}:
            return "law", "", "Global joint threshold and upper shape fit with scale held."
        if f == "genbeta" and {"scale"} < free <= {"scale", "shape1", "shape3"}:
            return "law", "", "Global joint scale and nuisance fit with upper shape held."
        if f == "nsbeta" and free in ({"min", "shape2"}, {"max", "shape1"}):
            return "law", "", "Global joint fit of one endpoint and the opposite shape."
        if f == "nsbeta" and free == {"min", "max"}:
            if point == "edge exponent >2":
                return "law", "", "Global fit of both endpoints with both shapes held above two."
            return "law", "", ("Both held shapes above one, at least one at most two. "
                               "Independent scaled outward errors on standardized support.")
    return "law", source, "Finite global fit eventually. Use the joint law in the proof."


def classify(x):
    f, h, p = x["family"], x["regime"], x["point"]
    free = set(x["free"].split("+"))
    if f == "fatigue":
        if h == "all free":
            return "unbounded", "fatigue.md", "Threshold collapse."
        return "law", "", "Gaussian on the free block."
    if f in PARETO | BETA and ("edge exponent" in p or
                                (f == "genbeta" and p == "shape2=1" and "scale" in free)):
        return edge(f, free, p)
    if x["status"] not in {"written", "lean"}:
        raise ValueError(f"No global decision for {f} / {h} / {p}")

    if (f, h, p) in {
            ("gb2", "all free", "lnorm [atlas limit 6]"),
            ("fpareto", "min", "shifted lnorm; subtract min before fitting [atlas limit 6]")}:
        return "law", "", ("Closed global fit on standardized log excesses. "
                           "Joint estimator and gains, with exact branch probabilities.")
    if p == "interior" and (f == "fpareto" or
                            (f == "gb2" and h in {"shape1", "shape3"})):
        return "law", "", "Gaussian on the free block after global restriction."
    if f == "genbeta" and p == "interior (regular stratum)" and h in {
            "scale", "scale+shape1", "scale+shape2"}:
        if h == "scale+shape1":
            return "law", "", "Fixed endpoint and lower shape. Includes shape2=1."
        return "law", "", "Fixed endpoint. True shape2 differs from one."
    if f in {"gpd", "pareto2"} and h == "all free":
        return "unbounded", "", "Free threshold collapse."
    if f == "bhatt" and "a" not in free and p.startswith("unif "):
        return "supremum", "", "Fixed width. The covering interval applies when centre is free."
    if x["local_type"] == "incompatible":
        return "incompatible", "", "No compatible fixed truth on this slice."
    if f == "sstd" and "sd" not in free and p == "two-piece t2 in ordinary scale":
        return "incompatible", "", "Finite held SD excludes this limit."
    if f in {"ged", "sged"} and "nu" in free:
        if p in {"nu=1/2", "0<nu<1/2"}:
            return "incompatible", "", "Free nu is at least one."
        if p == "1/2<nu<=1":
            return "law", "", "Only nu=1 is compatible. Use the constrained law."
    if f == "tlambda":
        if "lambda" in free and p.startswith("lambda>=1"):
            return "incompatible", "", "Free shape excludes this nonuniform truth."
        if p.startswith("interior"):
            if "mu" in free and "lambda" in free:
                return "law", "", "Gaussian for -1<lambda<1/2. Joint projection and exact lower-bound selection at lambda=-1."
            return "law", "", "Gaussian at every compatible lambda<1/2, including lambda<=-1."
        if h == "sigma" and p.startswith("lambda=1 or 2"):
            return "law", "", "Only the compatible uniform radius. See qualifications.csv for the alias."
    if f == "gev" and p == "xi=-1/2":
        if h == "mu":
            return "law", "", "Fixed location gives exact fits almost surely. Translated critical law from n ≥ 2."
        if h == "sigma":
            return "law", "", "Fixed positive scale gives exact fits for every sample. Translated critical law from n ≥ 2."
        if h == "xi":
            return "law", "", "Held shape gives a unique fit almost surely. Translated critical law from n ≥ 2."
        return "law", "", "Exact global fits exist almost surely from n = 2. Joint critical and reported laws."
    if f in {"gev", "gpd"} and p == "xi<-1/2":
        below = "Unbounded below -1." if "xi" not in free else "Below -1 is incompatible."
        if f == "gev" and h == "all free":
            return "law", "", ("Exact fits exist almost surely from n = 2. Poisson law above -1. "
                               "At -1 joint law for all coefficients, endpoint and clearance. "
                               "Contact and shape selection agree with high probability, "
                               "each with limiting probability one half. " + below)
        if f == "gev" and h == "mu":
            return "law", "", ("Exact fits exist almost surely from n = 2. Poisson law above -1. "
                               "At -1 contact and bound selection each have limiting probability "
                               "one half, jointly with scale, shape and clearance. " + below)
        if f == "gev" and h == "sigma":
            return "law", "", ("Exact fits exist. Poisson law above -1. At -1 contact and "
                               "bound selection each have limiting probability one half, "
                               "jointly with location, shape and clearance. " + below)
        if f == "gev" and h == "xi":
            return "law", "", ("Unique fixed-shape fit almost surely from n = 2. "
                               "Poisson root above -1 and certain contact at -1. " + below)
        if f == "gpd" and h == "mu":
            return "law", "", ("Exact selections exist from n = 1. Joint Poisson law above -1. "
                               "At -1 the fitted shape hits the bound and the endpoint hits "
                               "the maximum with limiting probability one half. " + below)
        if f == "gpd" and h in {"mu+sigma", "mu+xi", "sigma", "xi"}:
            return "law", "", ("Conditional on exact fits for -1<xi<-1/2. "
                               "At -1 the complete maximizing set is explicit. " + below)
        scope = "Map for -1<xi<-1/2. At -1 see jump.md. " + below
        return "law", "jump.md", scope
    if f == "gev" and p.startswith("interior"):
        if "xi" in free:
            return "law", "", "Gaussian for -1/2<xi<1. Joint projection and exact upper-bound selection at xi=1."
        return "law", "", "Gaussian for every held xi > -1/2, including xi >= 1."
    if f == "frechet" and "mu" in free and p == "interior":
        if "lambda" in free:
            return "law", "", "Gaussian for lambda>1. Joint projection and exact lower-bound selection at lambda=1."
        return "law", "", "Gaussian at every held lambda > 0, including lambda < 1."
    if f == "st" and "nu" in free and p == "interior":
        return "law", "", "Gaussian for nu>1. Joint projection and exact lower-bound selection for nu=1."
    if f == "bnbinom" and p == "pois [atlas limit 3]":
        return "law", "", "The Poisson rate is zero. Exact atom."
    if f == "cmp" and h == "lambda" and p.startswith("nu=0"):
        return "law", "", "Geometric truth requires 0 < lambda < 1."
    # Existing nonlocal evidence is retained at its stated scope, including
    # closed-model, quotient, set and exact degenerate conclusions.
    return "law", "", ""


def check_qualifications(rows):
    """Match the reviewed slices to the live verdicts and check theorem citations."""
    def key(x):
        return x["family"], x["held"], x["free"], x["point"]

    audit = read_csv(HERE / "qualifications.csv")
    laws = {key(x): x for x in rows if x["global_verdict"] == "law" and x["map_status"] == "lean"}
    indirect = {k for k, x in laws.items() if x["global_source"] != "coverage.csv"}
    if len({key(x) for x in audit}) != len(audit):
        raise ValueError("Duplicate qualification")
    if {key(x) for x in audit if x["kind"] != "covered"} != indirect:
        raise ValueError("Review the qualified Lean laws against qualifications.csv")
    refs = set()
    for x in audit:
        if key(x) not in laws or x["kind"] not in {"extension", "assembly", "estimator", "covered"}:
            raise ValueError(f"Invalid qualification for {key(x)}")
        if any(not x[field].strip() for field in ("proved", "qualification", "lean_refs")):
            raise ValueError(f"Incomplete qualification for {key(x)}")
        refs.update(x["lean_refs"].split())
    for ref in sorted(refs):
        module, name = ref.split("#")
        if not module.startswith("UnivariateML."):
            module = "Asymptotics." + module
        path = (HERE.parents[1] / "lean" / Path(*module.split("."))).with_suffix(".lean")
        pattern = r"\b(?:theorem|lemma)\s+(?:\w+\.)*" + re.escape(name) + r"\b"
        if not path.is_file() or not re.search(pattern, path.read_text(encoding="utf-8")):
            raise ValueError(f"Review Lean citation {ref}")
    print("Qualifications:", Counter(x["kind"] for x in audit), len(refs), "citations")


def check_written(rows, evidence):
    """Keep the proof plan aligned with the inventory without promoting any row."""
    def key(x):
        return x["family"], x["held"], x["free"], x["point"]

    laws = {key(x): (x, y) for x, y in zip(rows, evidence, strict=True)
            if x["global_verdict"] == "law" and x["map_status"] == "written"}
    plan = read_csv(HERE / "written.csv")
    if Counter(map(key, plan)) != Counter(laws.keys()):
        raise ValueError("Review written.csv against the written global laws")
    families = HERE.parents[1] / "lean" / "Asymptotics" / "Families"
    for item in plan:
        row, proof = laws[key(item)]
        source = HERE / item["source"]
        linked = (str(source.resolve().relative_to(HERE.parents[2])) in proof["evidence"]
                  if row["global_source"] == "coverage.csv"
                  else item["source"] == row["global_source"])
        if not linked or not source.is_file():
            raise ValueError(f"Review written source for {key(item)}")
        if not (families / (item["lean_start"] + ".lean")).is_file():
            raise ValueError(f"Missing starting module for {key(item)}")
    counts = Counter(x["route"] for x in plan)
    text = (HERE / "written.md").read_text(encoding="utf-8")
    table = re.findall(r"^\| `([a-z-]+)` \| (\d+) \|", text, re.MULTILINE)
    if sorted((name, int(n)) for name, n in table) != sorted(counts.items()):
        raise ValueError("Update the route table in written.md")
    print("Written laws:", len(plan), "rows in", len(counts),
          "route" if len(counts) == 1 else "routes")


def generate():
    rows = read_csv(HERE / "coverage.csv")
    atlas = read_csv(HERE.parent / "existence-atlas" / "atlas.csv")
    keys = [(x["family"], x["regime"], x["free"], x["point"]) for x in rows]
    if len(keys) != len(set(keys)) or hashlib.sha256(
            repr(sorted(keys)).encode()).hexdigest() != REVIEWED_KEYS:
        raise ValueError("Inventory keys changed. Review verdicts before updating the snapshot.")
    regimes = {(x["family"], x["held"], x["free"]): x for x in atlas if x["free"]}
    if {k[:3] for k in keys} != set(regimes):
        raise ValueError("Base atlas and coverage inventory disagree on fitting masks.")
    out = []
    local_counts = Counter()
    for x, key in zip(rows, keys):
        f, h, free, point = key
        verdict, proof, note = classify(x)
        if not x["evidence"] or (proof and not (HERE / proof).is_file()):
            raise ValueError(f"Missing evidence for {key}")
        local = x["status"].endswith("-local")
        if local:
            local_counts[f, verdict] += 1
        item = regimes[key[:3]]
        # For the local rows with no global MLE require the exact atlas
        # failure reference as an independent check on the model slice.
        ref = ""
        if verdict == "unbounded":
            ref = item["failure_evidence"]
            if local and (not ref or item["failure_status"] != "lean" or
                          item["criterion_status"] != "lean"):
                raise ValueError(f"Check the nonexistence evidence for {key}")
        out.append(dict(family=f, held=h, free=free, point=point,
                        global_verdict=verdict, global_source=proof or "coverage.csv",
                        map_status=x["status"], atlas_failure_reference=ref, scope=note))
    for family, laws, spikes in [
        ("fpareto", 0, 51), ("genbeta", 0, 15), ("nsbeta", 0, 28),
        ("pareto4", 0, 19), ("pareto3", 0, 8), ("fatigue", 0, 1),
    ]:
        if (local_counts[family, "law"], local_counts[family, "unbounded"]) != (laws, spikes):
            raise ValueError(f"Review local to global counts for {family}")
    check_qualifications(out)
    check_written(out, rows)
    print(len(regimes), "regimes,", len(rows), "rows")
    print(Counter(x["global_verdict"] for x in out))
    print("Local:", local_counts)
    buf = io.StringIO()
    writer = csv.DictWriter(buf, fieldnames=out[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(out)
    return buf.getvalue()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    target = HERE / "global.csv"
    content = generate()
    if args.check:
        if target.read_text(encoding="utf-8") != content:
            raise SystemExit("Stale global.csv. Run global_map.py to regenerate it.")
    else:
        target.write_text(content, encoding="utf-8")
