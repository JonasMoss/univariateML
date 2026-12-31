"""Validate and record paired native joint count measurements for #97."""
from collections import Counter
from hashlib import sha256
import json
from pathlib import Path
from random import Random
from statistics import median
import subprocess
import sys

from check_count64 import HERE
from count_fit import fit, verify
from count_samples import classify, samples
from verifier import bits, decode
from count_control import reference

MODES = ("ordinary", "verify", "cold", "seeded", "checked")


def fixtures():
    yield from samples()
    yield "repeat_100000", (0, 1, 2, 4)*25000
    yield "exact_shape", (0,)*13 + (2,)*3
    # Overdispersed draws from a fixed discrete mixture. randrange uses integers.
    rng = Random(97)
    for n in (16, 1024, 100000):
        for j in range(4):
            yield f"mix_{n}_{j}", tuple(rng.choice((0, 0, 0, 1, 2, 4, 6, 9)) for _ in range(n))


def parse(raw):
    ordinary, a, b, verdict, status, c, d, *data = raw.split()
    if len(data) != 26:
        raise ValueError(raw)
    row = dict(ordinary=ordinary, proposal=[a, b], verdict=verdict, result=status,
               words=None if (c, d) == ("-", "-") else [c, d])
    vals = list(map(int, data))
    row["ns"] = {mode: vals[i:i+2] for i, mode in zip(range(0, 10, 2), MODES, strict=True)}
    row["work"] = {mode: vals[i:i+4] for i, mode in
                   zip(range(10, 26, 4), MODES[1:], strict=True)}
    return row


def validate(row, xs):
    f = row["family"]
    proposal = tuple(map(decode, row["proposal"]))
    status, pair = fit(f, xs, proposal)
    expected = list(map(bits, pair)) if pair else None
    if (row["result"], row["words"], row["verdict"]) != (status, expected, verify(f, xs, proposal)):
        raise AssertionError(row)
    if row["regime"] == "finite":
        row["control"] = list(map(bits, reference(f, xs)))
        capped = max(xs) > 256 or sum(set(xs)) > 1024
        if status != ("inconclusive" if capped else "certified"):
            raise AssertionError(row)
        if pair and expected != row["control"]:
            raise AssertionError(row)
        if row["verdict"] == "certified" and row["proposal"] != row["control"]:
            raise AssertionError(row)
    elif row["ordinary"] != row["regime"]:
        raise AssertionError(row)
    if any(lo < 0 or hi < lo for lo, hi in row["ns"].values()):
        raise AssertionError(row)
    check, cold, seeded, checked = (row["work"][key] for key in MODES[1:])
    if row["ordinary"] != "ok":
        if checked != cold or seeded != cold:
            raise AssertionError(row)
    elif row["verdict"] == "certified":
        if checked != check:
            raise AssertionError(row)
    else:
        combined = [max(a, b) if i == 2 else a+b for i, (a, b) in enumerate(zip(check, seeded))]
        if checked != combined:
            raise AssertionError(row)


def run(exe):
    cases = [(name, f, xs) for name, xs in fixtures() for f in ("pig", "nbinom")]
    lines = [" ".join(map(str, (f, len(xs), *xs))) for _, f, xs in cases]
    prior = {(r["family"], r["name"]): r for r in
             map(json.loads, (HERE.parent / "count_fit.jsonl").read_text().splitlines())}
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (name, f, xs), line, raw in zip(cases, lines, out.splitlines(), strict=True):
        row = parse(raw)
        row.update(name=name, family=f, n=len(xs), maximum=max(xs), regime=classify(xs),
                   input_sha256=sha256(line.encode()).hexdigest())
        validate(row, xs)
        old = prior.pop((f, name), None)
        if old and any(row[k] != old[k] for k in ("input_sha256", "result", "regime")):
            raise AssertionError(row)
        yield row
    if prior:
        raise AssertionError("missing original count fixtures")


def report(rows):
    for f in ("pig", "nbinom"):
        group = [r for r in rows if r["family"] == f]
        print(f, Counter(r["verdict"] for r in group))
        finite = [r for r in group if r["result"] == "certified"]
        for n in (None, 16, 1024, 100000):
            subset = finite if n is None else [r for r in finite if r["name"].startswith(f"mix_{n}_")]
            print(n, len(subset), *(round(median(r["ns"][mode][0] for r in subset)/1000, 2)
                                   for mode in MODES))


if __name__ == "__main__":
    rows = list(run(Path(sys.argv[1]).resolve()))
    report(rows)
    Path(sys.argv[2]).write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
