"""Join U1 and Arb runs on exact requests, including repeated controls."""
import argparse
import csv
import json
import struct
from decimal import Decimal, localcontext
from collections import Counter, defaultdict
from pathlib import Path

from wire import HELD, PROFILE, decode_certificate, decode_request


def read(path):
    with path.open() as source:
        for line in source:
            yield json.loads(line)


def predictor_range(row, ref):
    """Diagnostic on the rounded solution, separate from the exact cut checks."""
    def value(w):
        return Decimal(struct.unpack(">d", w.to_bytes(8, "big"))[0])

    request = decode_request((row["request"] + "\n").encode())
    first, second = map(value, ref["words"])
    with localcontext() as ctx:
        ctx.prec = 90
        if request.family == "gumbel":
            t = [-value(w) / second for w in request.words]
        else:
            mu = value(request.fixed or 0)
            k = -first if request.family == "frechet" else first
            t = [k * (value(w) - mu).ln() for w in request.words]
        return max(map(abs, t)), (max(t) - min(t)) / 2


def compare(directory, reference, output):
    def key(row):
        return row["family"], row["stratum"], row["request"]

    controls = defaultdict(list)
    for row in read(reference):
        controls[key(row)].append(row)
    counts = defaultdict(Counter)
    ranges = []
    for group in ("scalar", "rectangle", "held"):
        for row in read(directory / (group + ".jsonl")):
            if row["stratum"] == "boundary":
                continue
            if not controls[key(row)]:
                raise ValueError(("missing Arb control", key(row)))
            ref = controls[key(row)].pop()
            result = row["result"]
            c = counts[row["family"], row["stratum"]]
            c["requests"] += 1
            if ref["decision"] != "certified":
                c["no_words"] += 1
                continue
            c["certified"] += 1
            c[str(ref["precision"])] += 1
            if result in ("accepted", "rejected"):
                if ref["match"] is not True:
                    raise ValueError(("word disagreement", key(row)))
                if result == "rejected":
                    req = decode_request((row["request"] + "\n").encode())
                    cert = decode_certificate((row["certificate"] + "\n").encode(), req)
                    words = [cert.first] if cert.second is None else [cert.first, cert.second]
                    if words != ref["words"]:
                        raise ValueError(("rejected record disagreement", key(row)))
                c[result + "_match"] += 1
            else:
                if ref["match"] is not None:
                    raise ValueError(("inconsistent producer status", key(row)))
                c["deferred_with_words"] += 1
                if group == "scalar" and row["stratum"] == "ordinary" and result == "witness":
                    ranges.append(predictor_range(row, ref))
    if any(controls.values()):
        raise ValueError("extra Arb records")
    stages = sorted({k for c in counts.values() for k in c if k.isdecimal()}, key=int)
    fields = ["requests", "certified", "no_words", "accepted_match", "rejected_match",
              "deferred_with_words", *stages]
    with output.open("w", newline="") as dest:
        writer = csv.writer(dest, lineterminator="\n")
        writer.writerow(["family", "stratum", *fields])
        for family in sorted(PROFILE | HELD):
            for s in ("ordinary", "stress"):
                c = counts[family, s]
                if not c:
                    raise ValueError(("missing stratum", family, s))
                writer.writerow([family, s, *[c[k] for k in fields]])
    print(sum(counts.values(), Counter()))
    if ranges:
        raw, centered = zip(*ranges)
        print(f"{len(raw)} ordinary scalar witness deferrals, "
              f"max absolute predictor {min(raw):.5f} to {max(raw):.5f}, "
              f"largest half-range {max(centered):.5f}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("reference", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    compare(args.directory, args.reference, args.output)
