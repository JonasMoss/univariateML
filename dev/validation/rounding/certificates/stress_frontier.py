"""Replay simultaneous extreme holds, even samples and 62:1:1 multiplicities."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from hashlib import sha256
import math
from pathlib import Path
import subprocess

from campaign import replay
from check_six import word
import stress_even
import stress_extreme
import stress_imbalance
import stress_unequal
import stress_split
import stress_repeated
import stress_huge
import stress_limits
from wire import Box, decode_certificate, encode_certificate, encode_request


COHORTS = (
    (stress_even, "fc9067d75ad86388971b61ed37c5a349df86ce1f011c442435394ee1c8a6ae32"),
    (stress_unequal, "2e4ecbbe9628d5bb3f095f532b104c36c089c88a189c55ea87b05c1dafcdd744"),
    (stress_imbalance, "001402b5c05b057d4b177fe292195b0725ea18611ece649f8f0ff4617a62cbef"),
    (stress_split, "84247fc6ef65e0a2871c555fd002c64564660dc8d74af76401da8794ebcf2e6b"),
    (stress_repeated, "8c959472698b1b6a74f966233af70905107d12c016bc3664ef93f48c67943904"),
    (stress_huge, "9257726d3d858d14497a1a05ecad7a1763d3861bc96eff08190d956b6c14b66a"),
    (stress_limits, "f328d29823b432e8b2687477edfbf45d1982f1b4b5d699c375103f6af1cb8a14"),
)


def check(exe, module, digest):
    rows = list(module.samples())
    batch = b"".join(encode_request(q) for _, q, _ in rows)
    if sha256(batch).hexdigest() != digest:
        raise AssertionError(("changed cohort", module.__name__))
    result = subprocess.run([exe], input=batch, stdout=subprocess.PIPE, check=True)
    reference = getattr(module, "reference", stress_extreme.reference)
    counts = Counter()
    for (label, q, args), raw in zip(rows, result.stdout.splitlines(keepends=True), strict=True):
        c = decode_certificate(raw, q)
        if encode_certificate(c) != raw:
            raise AssertionError(("noncanonical proposal", label, q))
        ctrl = reference(*args)
        if ctrl != reference(*args, digits=180):
            raise ArithmeticError(("unstable reference", label, q))
        (k, s), _ = ctrl
        kind = ("poweroverflow" if k == word(math.inf) else "scaleoverflow" if s == word(math.inf)
                else "scalezero" if s == 0 else "ok")
        if (c.status != kind or (kind != "poweroverflow" and c.first != k)
                or (kind == "ok" and c.second != s)):
            raise AssertionError((label, q, (kind, k, s), (c.status, c.first, c.second)))
        counts[kind] += 1
        yield label, encode_request(q)+raw, True
        if module is stress_even and label == (-32, "skew") and q.family == "gb2":
            # Shift both local endpoints together, preserving every saturation
            # tag and the output cells but losing one location score sign.
            b, t = c.locations
            width = b.hi - b.lo
            moved = Box(b.lo + 2*width, b.hi + 2*width)
            bad = replace(c, locations=(moved, t))
            yield "displaced location", encode_request(q)+encode_certificate(bad), False
        if module is stress_huge and label == (501, True, "gb2"):
            bad = replace(c, shift_box=Box(0, 0))
            yield "missing log shift", encode_request(q)+encode_certificate(bad), False
            bad = replace(c, status="scaleoverflow")
            yield "reversed boundary", encode_request(q)+encode_certificate(bad), False
        if module is stress_limits and q.family == "gb2":
            if label == ("finite", 64, True):
                bad = replace(c, second=c.second+1)
                yield "adjacent scale word", encode_request(q)+encode_certificate(bad), False
            if label == ("edges", -32, True):
                b, t = c.locations
                width = b.hi - b.lo
                bad = replace(c, locations=(Box(b.lo-2*width, b.hi-2*width), t))
                yield "displaced unequal gap", encode_request(q)+encode_certificate(bad), False
    print(module.__name__, counts, flush=True)


def main(exe, jobs, producer_only):
    records = [r for module, digest in COHORTS for r in check(exe, module, digest)]
    negatives = sum(not ok for _, _, ok in records)
    if negatives != 5:
        raise AssertionError("missing corruption check")
    if producer_only:
        return
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        groups = [records[i::jobs] for i in range(jobs)]
        results = pool.map(replay, ([pair for _, pair, _ in group] for group in groups))
        for group, (answers, _) in zip(groups, results, strict=True):
            for (label, pair, expected), answer in zip(group, answers, strict=True):
                if answer != expected:
                    raise AssertionError((label, pair.splitlines()[0], answer))
    print("Lean accepted", len(records)-negatives, "and rejected", negatives, "alterations")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only)
