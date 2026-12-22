#!/usr/bin/env python3
"""Ulp distance between each family's d/p/q and its nearest-binary64 truth.

Input: one CSV per family, written by check_dpqr_truth when
MLTEST_TRUTH_DUMP_DIR is set (columns kind, point, input, lower, log, ours,
truth, ambiguous). Quantile rows flagged ambiguous (an input on a discrete
jump, where the truth table accepts two lattice points) are counted apart.
Log probabilities are banded by |truth|: the contract's absolute floor
max(1, |v|) lets values near 0 lose all relative accuracy.

A truth table is meant to store the nearest binary64 to a high-precision
value. Where it does, distance 0 means the function returned the correctly
rounded result, and a distance of k means the error is between k - 1/2 and
k + 1/2 ulps. A defective stored value reads as an error of the function.

--truth-from OTHER_DUMP scores the outputs in DUMP_DIR against the truths of
another dump of the same points: use it to compare an old library version
after the tables have been corrected.

Usage: analyse.py [--truth-from OTHER_DUMP] DUMP_DIR OUT_DIR
"""
import argparse
import csv
import math
import pathlib
import struct
from collections import Counter, defaultdict

DIST = pathlib.Path(__file__).resolve().parents[3] / "univariateML-cpp/include/cppunivariate/distributions"
BINS = ["0", "1", "2-4", "5-64", "65-2^20", ">2^20", "wrong"]


def ordered(x):
    """Map a double to an integer that counts representable doubles."""
    (i,) = struct.unpack("<q", struct.pack("<d", x))
    return i if i >= 0 else -(i & 0x7FFFFFFFFFFFFFFF)


def ulps(ours, truth):
    """Distance in doubles; None when one side is NaN/inf and they differ."""
    if ours == truth or (math.isnan(ours) and math.isnan(truth)):
        return 0
    if not (math.isfinite(ours) and math.isfinite(truth)):
        return None
    return abs(ordered(ours) - ordered(truth))


def bin_of(d):
    if d is None:
        return "wrong"
    if d <= 1:
        return str(d)
    if d <= 4:
        return "2-4"
    if d <= 64:
        return "5-64"
    if d <= 2**20:
        return "65-2^20"
    return ">2^20"


def discrete(path):
    """Whether a dump holds a count law. Modifier variants have no dossier of
    their own: they count if every tabulated quantile is a whole number."""
    readme = DIST / path.stem / "README.md"
    if readme.exists():
        return "type: integer" in readme.read_text()
    with path.open() as f:
        quantiles = [float(row[6]) for row in csv.reader(f) if row[0] == "q"]
    return all(q.is_integer() for q in quantiles if math.isfinite(q))


def rows(path, other):
    """Dump rows, with the truth column taken from `other` when given."""
    mine = csv.reader(path.open())
    if other is None:
        yield from mine
        return
    for a, b in zip(mine, csv.reader((other / path.name).open()), strict=True):
        if a[:5] != b[:5]:
            raise SystemExit(f"{path.name}: the dumps hold different points")
        yield a[:6] + b[6:]


def main(dump, out, other=None):
    out.mkdir(parents=True, exist_ok=True)
    per = defaultdict(Counter)       # (family, kind) -> bins
    worst = {}                       # (family, kind) -> (ulps, row)
    totals = defaultdict(Counter)    # kind group -> bins
    skipped = Counter()              # family -> ambiguous quantile rows
    for path in sorted(dump.glob("*.csv")):
        fam = path.stem
        group_suffix = "/discrete" if discrete(path) else "/continuous"
        for kind, point, at, lower, log, ours, truth, ambiguous in rows(path, other):
            o, t = float(ours), float(truth)
            if kind == "q" and math.isnan(t):
                continue  # no defined quantile at this input
            if kind == "q" and ambiguous == "1":
                skipped[fam] += 1
                continue
            d = ulps(o, t)
            if kind == "log_p":
                band = "near0" if abs(t) < 1e-3 else ("mid" if abs(t) < 1 else "big")
                label = f"log_p[{band}]"
            elif kind == "q":
                label = "q_log" if log == "1" else "q"
            else:
                label = kind
            b = bin_of(d)
            per[(fam, label)][b] += 1
            totals[label + group_suffix][b] += 1
            score = math.inf if d is None else d
            if (fam, label) not in worst or score > worst[(fam, label)][0]:
                worst[(fam, label)] = (score, (point, at, lower, log, ours, truth))
    with (out / "by-family.csv").open("w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["family", "kind", "n"] + BINS + ["worst_ulps", "worst_point", "worst_input", "lower", "log", "ours", "truth"])
        for (fam, kind), c in sorted(per.items()):
            s, row = worst[(fam, kind)]
            w.writerow([fam, kind, sum(c.values())] + [c[b] for b in BINS] + [s] + list(row))
    with (out / "summary.csv").open("w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["kind", "n"] + BINS)
        for kind, c in sorted(totals.items()):
            w.writerow([kind, sum(c.values())] + [c[b] for b in BINS])
    print("ambiguous discrete quantile rows skipped:", sum(skipped.values()))
    fams = sorted({f for f, _ in per})
    labels = sorted({k for _, k in per})
    with (out / "max-ulps.csv").open("w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["family"] + labels)
        for fam in fams:
            w.writerow([fam] + [worst[(fam, k)][0] if (fam, k) in worst else "" for k in labels])
    for k in labels:
        ok = [fam for fam in fams if (fam, k) in worst and worst[(fam, k)][0] <= 1]
        cr = [fam for fam in fams if (fam, k) in worst and worst[(fam, k)][0] == 0]
        have = sum(1 for fam in fams if (fam, k) in worst)
        print(f"{k:14s} families with every value <=1 ulp: {len(ok)}/{have}; all correctly rounded: {cr}")
    for kind, c in sorted(totals.items()):
        n = sum(c.values())
        print(f"{kind:22s} n={n:6d} " + " ".join(f"{b}:{100*c[b]/n:5.1f}%" for b in BINS))


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--truth-from", type=pathlib.Path)
    parser.add_argument("dump", type=pathlib.Path)
    parser.add_argument("out", type=pathlib.Path)
    options = parser.parse_args()
    main(options.dump, options.out, options.truth_from)
