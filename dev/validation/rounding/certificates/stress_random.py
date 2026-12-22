"""Compare randomized U1 proposals, numerical controls and Lean verdicts."""
import argparse
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from hashlib import sha256
import json
import math
from pathlib import Path
import subprocess

from campaign import replay
from check_six import word
import random_data
import random_gaps
import random_shapes
from wire import decode_certificate, encode_certificate, encode_request


COHORTS = (random_shapes, random_gaps, random_data)
# Pin the exact U1 inputs of each published cohort and require complete coverage.
EDGE_DIGEST = "a9555383c06442f7ee0f13714e40cbf847cae2721c7cd9ecbb59e425e9907dd1"
PINNED = {
    (5901, 48): (
        "840de4f064a66c8c717e5ad8c1e41516e2591c387edde660ddb67ea48c1ea495",
        "31e70ea18c1217b35cb450b7b6f35ff7e89df2da1101af8d7e6b7ed48e2148d4",
        "2e98bc930b7bc95ab2941f203d9dc4f8e57bd93ba0d03632b6eb5b678daf4a10",
    ),
    (6001, 96): (
        "896deca27745236d7009203f7c0b8bd3553cf503602448870c838b7662e3777d",
        "c0c8b58b0564bebc89c59e69ba7734bd0c4fbecd348f92c19156ea59d8c56766",
        "97755b9d04cbbd193065adafccb6dbebc738753cf4e7653941bd3bea159f5ec8",
    ),
    (6101, 240): (
        "57672a47892c7ed9316584a1d67b9da6011c07e84f3e1f37251d0779bb42437b",
        "ed4c6d3a754907b5c07de1b8c1e70045f55a27f9875a5f9e2b681bb2f2c05a1d",
        "bbb27895e3fe5dd1044fc9bf4567e02c8c3e661cbed15773e0c3d6350349eb65",
    ),
}


def claim(k, s):
    if k == word(math.inf):
        return "poweroverflow", None, None
    if s == word(math.inf):
        return "scaleoverflow", k, None
    if s == 0:
        return "scalezero", k, None
    return "ok", k, s


def compare(cert, diagnostic, control, accepted):
    stage, *words = diagnostic.split()
    proposed = cert.status != "defer"
    if (stage == "proposal") != proposed or len(words) != (2 if stage in ("range", "witness") else 0):
        raise ValueError(diagnostic)
    candidate = tuple(map(int, words))
    issues = []
    if accepted is not None and proposed != accepted:
        issues.append("rejected-proposal" if proposed else "accepted-defer")
    if control is None:
        issues.append("unresolved-control")
    elif proposed and (cert.status, cert.first, cert.second) != claim(*control):
        issues.append("proposal-disagreement")
    elif candidate and candidate != control:
        issues.append("candidate-disagreement")
    return issues


def check(module, rows, output, diagnostics, verdicts):
    for i, ((label, q, args), raw, diag, accepted) in enumerate(zip(
            rows, output.splitlines(keepends=True), diagnostics.decode("ascii").splitlines(),
            verdicts, strict=True)):
        cert = decode_certificate(raw, q)
        if encode_certificate(cert) != raw:
            raise ValueError(("noncanonical proposal", q))
        try:
            low, _ = module.reference(*args, digits=100)
            high, _ = module.reference(*args, digits=180)
            error = None if low == high else "unstable words"
        except (ArithmeticError, ValueError) as exc:
            error = str(exc) or type(exc).__name__
        control = None if error else high
        yield dict(index=i, design=label, family=q.family, request=encode_request(q).decode().strip(),
                   diagnostic=diag, status=cert.status, mode=cert.mode, first=cert.first,
                   second=cert.second, control=control, error=error, accepted=accepted,
                   issues=compare(cert, diag, control, accepted))


def run(config):
    index, args = config
    module = COHORTS[index]
    pinned = PINNED.get((args.seed, args.count))
    seed = args.seed + index
    if args.edges:
        expected = EDGE_DIGEST if (seed, args.count) == (5902, 48) else None
        rows = list(random_gaps.samples(seed, args.count, edges=True))
    else:
        expected = pinned[index] if pinned else None
        rows = list(module.samples(seed, args.count))
    requests = [encode_request(q) for _, q, _ in rows]
    batch = b"".join(requests)
    digest = sha256(batch).hexdigest()
    if len(rows) != args.count or (expected and digest != expected):
        raise ValueError((module.__name__, len(rows), digest))
    p = subprocess.run([args.producer, "--audit-asymmetric"], input=batch,
                       capture_output=True, check=True)
    verdicts = [None]*len(rows)
    if not args.producer_only:
        pairs = [q+r for q, r in zip(requests, p.stdout.splitlines(keepends=True), strict=True)]
        verdicts, _ = replay(pairs)
    records = list(check(module, rows, p.stdout, p.stderr, verdicts))
    for record in records:
        record.update(cohort=module.__name__, seed=seed, edges=args.edges)
        if expected and record["status"] == "defer":
            record["issues"].append("lost-coverage")
    return digest, records


def main(args):
    rows = []
    # Separate processes keep mpmath's precision context local to each cohort.
    indices = [1] if args.edges else range(len(COHORTS))
    with ProcessPoolExecutor(max_workers=args.jobs) as pool:
        for digest, group in pool.map(run, [(i, args) for i in indices]):
            print(group[0]["cohort"], group[0]["seed"], digest, flush=True)
            print(Counter(r["status"] for r in group), flush=True)
            rows.extend(group)
    if args.jsonl:
        with args.jsonl.open("w") as out:
            for row in rows:
                print(json.dumps(row), file=out)
    for row in rows:
        if row["issues"] or row["status"] == "defer":
            print(json.dumps(row))
    if not args.producer_only:
        print("Lean accepted", sum(r["accepted"] for r in rows), "of", len(rows))
    if any(row["issues"] for row in rows):
        raise SystemExit("Unexpected outcomes")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 4), default=1)
    parser.add_argument("--edges", action="store_true",
                        help="only run the split cohort at exponent band endpoints (seed + 1)")
    parser.add_argument("--producer-only", action="store_true")
    parser.add_argument("--seed", type=int, default=5901, help="first of three consecutive seeds")
    parser.add_argument("--count", type=int, default=48, help="requests per cohort")
    parser.add_argument("--jsonl", type=Path)
    args = parser.parse_args()
    if args.count < 1:
        parser.error("--count must be positive")
    args.producer = args.producer.resolve()
    main(args)
