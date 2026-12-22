"""Compare joint native answers, portable witnesses and Lean verdicts separately."""
import argparse
import csv
import subprocess
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from campaign_arb import compare
from campaign_joint import cases
from check_improvements import SEEDS, verify
from check_padding import FRESH
from wire import decode_certificate, encode_certificate, encode_request


def audit(exe, requests):
    run = subprocess.run([exe.resolve(), "--audit-joint"], input=b"".join(requests),
                         check=True, capture_output=True)
    return list(zip(run.stdout.splitlines(keepends=True),
                    run.stderr.decode("ascii").splitlines(), strict=True))


def check(req, line, record, reference):
    raw, diag = record
    reason, *words = diag.split()
    cert = decode_certificate(raw, req)
    if encode_certificate(cert) != raw:
        raise ValueError(("noncanonical", raw))
    if reason == "unresolved":
        if words or cert.status != "defer":
            raise AssertionError(record)
        return reason, None
    if list(map(int, words)) != reference:
        raise AssertionError(("native disagreement with Arb", line, record, reference))
    if reason == "witness" and cert.status == "defer":
        return reason, None
    if (reason != "proposal" or cert.status != "ok" or
            [cert.first, cert.second] != reference):
        raise AssertionError(("invalid proposal", line, record))
    return reason, line + raw


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("before", type=Path)
    parser.add_argument("after", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=4)
    args = parser.parse_args()
    samples = [(seed, s, r) for seed in (*SEEDS, FRESH) for s, r in cases(64, seed)
               if s == "ordinary" or (s == "stress" and seed in SEEDS)]
    lines = [encode_request(r) for _, _, r in samples]
    with ThreadPoolExecutor(args.jobs) as pool:
        before, after = pool.map(lambda exe: audit(exe, lines), (args.before, args.after))
    trials, pairs = [], []
    for (seed, s, req), line, a, b in zip(samples, lines, before, after, strict=True):
        ref = compare(s, req, line, b[0])
        if ref["decision"] != "certified":
            raise AssertionError(("inconclusive Arb control", ref))
        old, new = (check(req, line, row, ref["words"]) for row in (a, b))
        trials.append(((seed, s, req.family), old, new))
        pairs.extend(pair for _, pair in (old, new) if pair)
    verdicts = verify(pairs, args.jobs)

    def status(record):
        reason, pair = record
        if pair is None:
            return reason
        return "accepted" if verdicts[pair] else "rejected"

    groups = defaultdict(Counter)
    for key, a, b in trials:
        old, new = status(a), status(b)
        if ((old == "accepted" and new != old) or
                (old != "unresolved" and new == "unresolved") or
                (key[1] == "ordinary" and new != "accepted")):
            raise AssertionError(("regression", key, old, new, a, b))
        c = groups[key]
        c["before_" + old] += 1
        c["after_" + new] += 1
        c["native_gained"] += old == "unresolved" and new != old
        c["lean_gained"] += old != "accepted" and new == "accepted"

    fields = [prefix + stage for prefix in ("before_", "after_")
              for stage in ("unresolved", "witness", "rejected", "accepted")]
    fields.extend(("native_gained", "lean_gained"))
    with args.output.open("w", newline="") as sink:
        writer = csv.writer(sink, lineterminator="\n")
        writer.writerow(["seed", "stratum", "family", *fields])
        for key, c in sorted(groups.items()):
            writer.writerow([*key, *[c[f] for f in fields]])
    for s in ("ordinary", "stress"):
        print(s, sum((c for key, c in groups.items() if key[1] == s), Counter()))


if __name__ == "__main__":
    main()
