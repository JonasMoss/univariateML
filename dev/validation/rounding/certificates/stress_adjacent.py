"""Exercise adjacent binary64 observations at extreme exponents in six U1 models."""
import argparse
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from hashlib import sha256
import math
from pathlib import Path
import sys

from campaign import replay
from check_bridge import run
from check_six import request
from wire import ASYM, decode_certificate, encode_certificate, encode_request


def cases():
    # Cross the normal/subnormal boundary, start inside several binades and
    # end exactly at the largest finite word. All six fits use the same data.
    patterns = [(0, 1, 2), (3, 0, 1), (1, 0, 3, 1, 2), (2, 3, 4, 0, 1)]
    for family in ["cauchy", *sorted(ASYM)]:
        for i, e in enumerate((-1022, -1021, -1000, -970, -800, -500,
                               500, 800, 970, 1000, 1022, 1023)):
            base = math.ldexp(1.5 if i % 2 else 1., e)
            if e == -1022:
                base = math.nextafter(base, 0.)
            if e == 1023:
                base = sys.float_info.max - 4 * math.ulp(sys.float_info.max)
            xs = [base + j * math.ulp(base) for j in patterns[i % len(patterns)]]
            holds = [] if family == "cauchy" else [2.]
            if family in {"gb2", "fpareto"}:
                holds.append(1.)
            if family in {"fpareto", "pareto4"}:
                holds.append(math.ldexp(1. if i % 2 else -1., e-2))
            yield e, request(family, xs, *holds)


def main(exe, jobs, producer_only, require_all):
    samples = list(cases())
    lines = [encode_request(q) for _, q in samples]
    batch = b"".join(lines)
    print(len(lines), "requests,", len(set(lines)), "unique,", sha256(batch).hexdigest())
    out, _ = run([exe], batch)
    tally = defaultdict(Counter)
    pairs, proposed = [], []
    for (e, q), line, raw in zip(samples, lines, out.splitlines(keepends=True), strict=True):
        cert = decode_certificate(raw, q)
        # All samples are interior and nonconstant. No Cauchy atom has half mass.
        if encode_certificate(cert) != raw or cert.status not in {"ok", "defer"}:
            raise AssertionError((q.family, e, raw))
        if cert.status == "defer":
            print("defer", q.family, e)
        tally[q.family][cert.status] += 1
        pairs.append(line + raw)
        proposed.append(cert.status == "ok")
    for family, counts in tally.items():
        print(family, dict(counts))
    print("producer", sum(proposed), "proposals", flush=True)
    if not producer_only:
        with ThreadPoolExecutor(max_workers=jobs) as pool:
            answers = [None] * len(pairs)
            shards = pool.map(replay, (pairs[i::jobs] for i in range(jobs)))
            for i, (verdicts, _) in enumerate(shards):
                answers[i::jobs] = verdicts
        rows = zip(samples, proposed, answers, strict=True)
        mismatches = [(q.family, e) for (e, q), ok, accepted in rows if ok != accepted]
        print("Lean accepted", sum(answers), "unexpected verdicts", len(mismatches))
        if mismatches:
            raise AssertionError(mismatches)
    if require_all and not all(proposed):
        raise AssertionError("deferred requests")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true", help="skip Lean replay")
    parser.add_argument("--require-all", action="store_true", help="fail on any deferral")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only, args.require_all)
