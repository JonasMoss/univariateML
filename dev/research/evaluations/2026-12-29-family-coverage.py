"""Reproduce the ten-family comparison for #151. Read-only, with --csv for each held set."""

import argparse
import csv
import itertools
import sys
from collections import Counter
from pathlib import Path

import yaml

RESEARCH = Path(__file__).resolve().parents[1]
DIST = RESEARCH.parents[1] / "univariateML-cpp/include/cppunivariate/distributions"
FAMILIES = "qgauss pgw hyperbolic gig gh vg sas sinexp ferguson ssqnorm".split()
SOURCES = {
    "atlas": "existence-atlas/atlas.csv",
    "uniqueness": "evaluations/2026-12-21-uniqueness-audit/regimes.csv",
    "global": "asymptotics-coverage/global.csv",
    "closure": "law-closure/slices.csv",
    "regular": "regular-mle/coverage.csv",
}


def read(path):
    with (RESEARCH / path).open(encoding="utf-8", newline="") as stream:
        return list(csv.DictReader(stream))


def slices(dossiers):
    # Match the mathematical catalogue. A fully specified law is only an evaluation.
    for name in FAMILIES:
        params = sorted(p["name"] for p in dossiers[name]["params"])
        for size in range(len(params)):
            for held in itertools.combinations(params, size):
                free = sorted(set(params) - set(held))
                yield name, "+".join(held) or "all free", "+".join(free)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--csv", action="store_true", help="print raw row counts for each slice")
    args = parser.parse_args()
    dossiers = {}
    for path in sorted(DIST.glob("*/README.md")):
        data = yaml.safe_load(path.read_text(encoding="utf-8").split("---", 2)[1])
        if data.get("stage", "fit") == "fit":
            dossiers[data["id"]] = data

    tables = {key: read(path) for key, path in SOURCES.items()}
    counts = {key: Counter((r["family"], r["held"]) for r in rows)
              for key, rows in tables.items()}
    masks = list(slices(dossiers))
    if args.csv:
        writer = csv.writer(sys.stdout, lineterminator="\n")
        writer.writerow(["family", "held", "free", *counts])
        for name, held, free in masks:
            writer.writerow([name, held, free, *(c[name, held] for c in counts.values())])
        return

    print(f"{len(dossiers)} fitters")
    for key, rows in tables.items():
        missing = dossiers.keys() - {r["family"] for r in rows}
        print(f"{key}: {len(rows)} rows, fitters absent: {', '.join(sorted(missing)) or 'none'}")
    print("\nDistinct held sets with at least one free coefficient")
    print("family slices", *counts, "numeric_covariance_regimes_available/declared")
    for name in FAMILIES:
        keys = [(f, h) for f, h, _ in masks if f == name]
        numeric = dossiers[name]["inference_numeric"]
        print(name, len(keys), *(sum(k in c for k in keys) for c in counts.values()),
              f"{sum(r['available'] for r in numeric)}/{len(numeric)}")
    print("total", len(masks), *(sum((f, h) in c for f, h, _ in masks) for c in counts.values()))

    # Test the meaning of numbered references independently of generator success.
    for row in read("existence-atlas/proofs.csv"):
        name = row["family"]
        if name not in FAMILIES or not row["question"].startswith("path:"):
            continue
        index = int(row["question"].split(":")[1])
        limits = dossiers[name]["limits"]
        matches = [i for i, rule in enumerate(limits, 1) if rule["when"] == row["claim"]]
        if index not in matches:
            print(f"{name} {row['question']} text now matches limit indices {matches}")


if __name__ == "__main__":
    main()
