"""Run the stratified U1 campaign. See campaign.md for setup and interpretation."""
import argparse
import csv
import json
import subprocess
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from time import perf_counter

import campaign_exact
import campaign_held
import campaign_joint
from campaign_precision import coarsen
from wire import EXACT, HELD, PROFILE, decode_certificate, encode_certificate, encode_request

HERE = Path(__file__).resolve().parent
STRATA = ("ordinary", "stress", "boundary")
REASONS = ("invalid", "unbounded", "unresolved", "witness", "other")
DIGITS = (16, 20, 24)


def batches(count, seed):
    groups = {"exact": list(campaign_exact.cases(count, seed)),
              "held": list(campaign_held.cases(count, seed)),
              "scalar": [], "rectangle": []}
    for s, req in campaign_joint.cases(count, seed):
        key = "rectangle" if req.family in ("logistic", "loglogistic") else "scalar"
        groups[key].append((s, req))
    counts = Counter((req.family, s) for rows in groups.values() for s, req in rows)
    if counts != {(f, s): count for f in EXACT | HELD | PROFILE for s in STRATA}:
        raise ValueError("incomplete strata")
    return groups


def replay(data):
    start = perf_counter()
    p = subprocess.run(["lean", "--run", "../validation/rounding/certificates/Verify.lean"],
                       cwd=HERE.parents[2] / "lean", input=b"".join(data),
                       stdout=subprocess.PIPE, check=True)
    answers = p.stdout.splitlines(keepends=True)
    if len(answers) != len(data) or any(a not in (b"accept\n", b"reject\n") for a in answers):
        raise ValueError("missing or invalid verdict")
    return [a == b"accept\n" for a in answers], perf_counter() - start


def run(name, cases, args):
    requests = [encode_request(req) for _, req in cases]
    start = perf_counter()
    p = subprocess.run([args.producer, "--diagnostics"], input=b"".join(requests),
                       capture_output=True, check=True)
    timing = {"producer_s": perf_counter() - start, "bytes": len(p.stdout)}
    records = p.stdout.splitlines(keepends=True)
    diagnostics = p.stderr.decode("ascii").splitlines()
    inputs, results = [], []
    for (s, req), line, raw, reason in zip(cases, requests, records, diagnostics, strict=True):
        cert = decode_certificate(raw, req)
        if encode_certificate(cert) != raw:
            raise ValueError("noncanonical certificate")
        if cert.status == "defer":
            if reason not in REASONS:
                raise ValueError(reason)
        elif reason == "proposal":
            inputs.append(line + raw)
        else:
            raise ValueError(reason)
        results.append(dict(stratum=s, family=req.family, request=line.decode().rstrip(),
                            status=cert.status, result=reason))
    print(name, len(inputs), "proposals from", len(cases), "requests", flush=True)
    answers, timing["replay_s"] = replay(inputs)
    verdicts = iter(answers)
    probes, targets = [], []
    sampled = Counter()
    for row, (_, req), line, raw in zip(results, cases, requests, records, strict=True):
        if row["result"] != "proposal":
            continue
        if not next(verdicts):
            row["result"] = "rejected"
            row["certificate"] = raw.decode().rstrip()
            continue
        row["result"] = "accepted"
        key = (req.family, row["stratum"])
        if req.family in EXACT or sampled[key] >= args.probes:
            continue
        cert = decode_certificate(raw, req)
        if cert.mode == "reflect":
            continue
        sampled[key] += 1
        for d in DIGITS:
            probes.append(line + encode_certificate(coarsen(cert, d)))
            targets.append((row, str(d)))
    timing["precision_s"] = 0
    if probes:
        decisions, timing["precision_s"] = replay(probes)
        for (row, d), ok in zip(targets, decisions, strict=True):
            row[d] = ok
    print(name, Counter(r["result"] for r in results), timing, flush=True)
    (args.output / (name + ".jsonl")).write_text("".join(json.dumps(r) + "\n" for r in results))
    return results, timing


def summarize(rows, path):
    keys = ("accepted", "rejected", *REASONS)
    with path.open("w", newline="") as f:
        out = csv.writer(f, lineterminator="\n")
        out.writerow(["family", "stratum", "requests", "unique", "accepted_ok", *keys,
                      "probed", *[f"pass_{d}" for d in DIGITS]])
        for family in sorted(EXACT | PROFILE | HELD):
            for s in STRATA:
                group = [r for r in rows if r["family"] == family and r["stratum"] == s]
                total = Counter(r["result"] for r in group)
                ok = sum(r["result"] == "accepted" and r["status"] == "ok" for r in group)
                out.writerow([family, s, len(group), len({r["request"] for r in group}), ok,
                              *[total[k] for k in keys], sum("16" in r for r in group),
                              *[sum(r.get(str(d), False) for r in group) for d in DIGITS]])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--count", type=int, default=64)
    parser.add_argument("--seed", type=int, default=2901)
    parser.add_argument("--probes", type=int, default=4)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=4)
    args = parser.parse_args()
    if args.count < 1 or args.probes < 0:
        parser.error("count must be positive and probes nonnegative")
    args.producer = args.producer.resolve()
    args.output.mkdir(parents=True, exist_ok=True)
    groups = batches(args.count, args.seed)
    with ThreadPoolExecutor(args.jobs) as pool:
        tasks = {k: pool.submit(run, k, v, args) for k, v in groups.items()}
        timings = {k: t.result()[1] for k, t in tasks.items()}
    rows = [r for t in tasks.values() for r in t.result()[0]]
    summarize(rows, args.output / "summary.csv")
    (args.output / "timings.json").write_text(json.dumps(timings, indent=2) + "\n")
    print(Counter(r["result"] for r in rows))


if __name__ == "__main__":
    main()
