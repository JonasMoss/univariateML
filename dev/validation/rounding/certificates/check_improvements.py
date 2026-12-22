"""Paired U1 replay of the original and revised producers on joint fits.

Pass the two executables and a CSV output path, with LEAN_PATH set for Verify.lean.
Seed 2901 is the original campaign. Seed 7319 is held out.
"""
import argparse
import csv
import subprocess
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from pathlib import Path

from campaign import replay
from campaign_joint import FAMILIES, cases
from wire import decode_certificate, encode_certificate, encode_request

SEEDS = (2901, 7319)
SCALAR = ("weibull", "gumbel", "frechet")
COLUMNS = ("requests", "baseline_accepted", "baseline_deferred", "baseline_rejected",
           "new_accepted", "new_deferred", "new_rejected", "gained", "retained", "lost",
           "became_deferred", "became_rejected", "word_changes")


def inputs(stratum):
    samples = []
    previous = set()
    overlap = set()
    for seed in SEEDS:
        requests = [req for s, req in cases(64, seed) if s == stratum]
        if Counter(req.family for req in requests) != {f: 64 for f in FAMILIES}:
            raise AssertionError(("incomplete stratum", stratum))
        overlap = previous.intersection(requests)
        if overlap and stratum == "ordinary":
            raise AssertionError(("repeated training requests", overlap))
        previous.update(requests)
        samples.extend((seed, req) for req in requests)
    print(f"{len(samples)} {stratum} requests, {len(overlap)} shared across seeds", flush=True)
    return samples


def produce(exe, samples):
    lines = [encode_request(req) for _, req in samples]
    result = subprocess.run([exe.resolve()], input=b"".join(lines), stdout=subprocess.PIPE,
                            check=True)
    rows = result.stdout.splitlines(keepends=True)
    records = []
    for (_, req), line, raw in zip(samples, lines, rows, strict=True):
        cert = decode_certificate(raw, req)
        if encode_certificate(cert) != raw or cert.status not in ("ok", "defer"):
            raise ValueError(("unexpected producer output", raw))
        records.append((cert, line + raw if cert.status == "ok" else None))
    return records


def arb_control(samples, revised, stratum):
    """Solve independently, including cases where the producer deferred."""
    from campaign_arb import compare

    counts = Counter()
    for (seed, req), (cert, _) in zip(samples, revised, strict=True):
        row = compare(stratum, req, encode_request(req), encode_certificate(cert))
        if row["decision"] != "certified" or (cert.status == "ok" and row["match"] is not True):
            raise AssertionError(("Arb control failed", seed, row))
        if row["match"]:
            counts[seed] += len(row["words"])
    print("Words matching Arb by seed", dict(counts), flush=True)


def shift_attacks(records):
    """Keep the checked words, logs and powers, removing one nonzero shift at a time."""
    attacks = {}
    for cert, original in records:
        family = cert.request.family
        if not original or family not in SCALAR:
            continue
        for side in ("a", "b"):
            probe = getattr(cert, side)
            if probe.shift and (family, side) not in attacks:
                wrong = replace(cert, **{side: replace(probe, shift=0)})
                attacks[family, side] = original, encode_request(cert.request) + encode_certificate(wrong)
    return attacks


def verify(pairs, jobs):
    # Deduplicate the entire bound pair, never just the answer or sample.
    # Sort by size so the periodic 64-observation cases share the workers.
    distinct = sorted(dict.fromkeys(pairs), key=len, reverse=True)
    print(f"Replaying {len(distinct)} distinct pairs with {jobs} workers", flush=True)
    batches = [distinct[i::jobs] for i in range(jobs)]
    verdicts = {}
    with ThreadPoolExecutor(jobs) as pool:
        for batch, (answers, _) in zip(batches, pool.map(replay, batches), strict=True):
            verdicts.update(zip(batch, answers, strict=True))
    return verdicts


def summarize(samples, baseline, revised, verdicts, output):
    def status(pair):
        if pair is None:
            return "deferred"
        return "accepted" if verdicts[pair] else "rejected"

    groups = defaultdict(Counter)
    for (seed, req), (a, old), (b, new) in zip(samples, baseline, revised, strict=True):
        before, after = status(old), status(new)
        counts = groups[seed, req.family]
        counts["requests"] += 1
        counts["baseline_" + before] += 1
        counts["new_" + after] += 1
        if before == "accepted":
            counts["retained" if after == "accepted" else "lost"] += 1
        elif after == "accepted":
            counts["gained"] += 1
        if after != before and after != "accepted":
            counts["became_" + after] += 1
        changed = old is not None and new is not None and (a.first, a.second) != (b.first, b.second)
        if changed:
            counts["word_changes"] += 1
        if after != "accepted" or changed:
            print(seed, before, after, encode_request(req).decode().rstrip())

    with output.open("w", newline="") as sink:
        writer = csv.writer(sink, lineterminator="\n")
        writer.writerow(["seed", "family", *COLUMNS])
        for seed in SEEDS:
            total = Counter()
            for family in FAMILIES:
                counts = groups[seed, family]
                total.update(counts)
                writer.writerow([seed, family, *[counts[k] for k in COLUMNS]])
            print(seed, dict(total))
    if any(c["lost"] or c["word_changes"] or c["became_deferred"] for c in groups.values()):
        raise AssertionError("producer regression, see comparison CSV")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("revised", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=4)
    parser.add_argument("--arb", action="store_true", help="compare against python-flint controls")
    parser.add_argument("--stratum", choices=("ordinary", "stress"), default="ordinary")
    args = parser.parse_args()
    samples = inputs(args.stratum)
    baseline = produce(args.baseline, samples)
    revised = produce(args.revised, samples)
    if args.arb:
        arb_control(samples, revised, args.stratum)
    attacks = shift_attacks(revised) if args.stratum == "ordinary" else {}
    pairs = [pair for records in (baseline, revised) for _, pair in records if pair]
    pairs.extend(bad for _, bad in attacks.values())
    verdicts = verify(pairs, args.jobs)
    summarize(samples, baseline, revised, verdicts, args.output)
    if args.stratum == "ordinary":
        for family in SCALAR:
            for side in ("a", "b"):
                if (family, side) not in attacks or not verdicts[attacks[family, side][0]]:
                    raise AssertionError(("no accepted shift control", family, side))
    for name, (_, bad) in attacks.items():
        if verdicts[bad]:
            raise AssertionError(("accepted incorrect shift", name))
    if attacks:
        print(f"Rejected all {len(attacks)} altered shifts")


if __name__ == "__main__":
    main()
