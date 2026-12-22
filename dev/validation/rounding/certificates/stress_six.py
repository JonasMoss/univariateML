"""Generate and independently replay the six-family stress cases in stress_six.md."""
import argparse
from concurrent.futures import ThreadPoolExecutor
from collections import Counter, defaultdict
from hashlib import sha256
import math
from pathlib import Path
import random
import sys

from campaign import replay
from check_bridge import run
from check_six import request
from wire import ASYM, decode_certificate, encode_certificate, encode_request


def cauchy(rng):
    for i in range(72):
        a = math.ldexp(rng.randint(1, 255), rng.randint(-1020, 990))
        b = math.nextafter(a, math.inf)
        # Adjacent positive words, signed zeros and repeats in arbitrary order.
        for xs, expected in (([0., -0., 0., a, b], "unbounded"),
                             ([0., -0., a, a], "multiple"),
                             ([0., -0., a, b], "unattained")):
            rng.shuffle(xs)
            yield "atom", request("cauchy", xs), expected

        xs = [x / 16 for x in rng.sample(range(-512, 513), 3 + i % 5)]
        yield "ordinary", request("cauchy", xs), None

        u, v = rng.sample(range(1, 4096), 2)
        xs = [u, -u, v, -v] + ([0.] if i % 2 else [])
        rng.shuffle(xs)
        yield "reflection", request("cauchy", xs), "ok"

        # Three distinct positive levels, including a pair one ulp apart.
        yield "range", request("cauchy", [a, b, 2*a]), None


def rectangles(family, rng):
    shifted = family in {"pareto4", "fpareto"}

    def sample(xs, a, b, mu=0.):
        holds = [a]
        if family in {"gb2", "fpareto"}:
            holds.append(b)
        if shifted:
            holds.append(mu)
        return request(family, xs, *holds)

    for i in range(144):
        a, b = rng.randint(1, 256)/32, rng.randint(1, 256)/32
        mu = -rng.randint(1, 128)/8 if shifted else 0.
        endpoint = (mu, math.nextafter(mu, -math.inf), -0. if not shifted else mu)[i % 3]
        xs = [endpoint, mu + 1., mu + rng.randint(2, 1024)]
        rng.shuffle(xs)
        yield "endpoint", sample(xs, a, b, mu), "invalid"

    for i in range(48):
        x = rng.randint(1, 2**20)/1024
        yield "constant", sample([x]*(2 + i % 5), 2., 1.), "unbounded"

    for i in range(192):
        # First 12 cases straddle the extended log bound 64, then span
        # ordinary binades through subnormal data. Keep all excesses positive.
        e = 82 + i if i < 12 else rng.randrange(94, 1024)
        small = math.ldexp(1., -e if i % 2 else -e-51)
        mu = -small if shifted else 0.
        xs = [small, rng.randint(1, 4096)/512, math.ldexp(1., e)]
        rng.shuffle(xs)
        yield "range", sample(xs, 2., 1., mu), None

    for i in range(24):
        ys = [x / 16 for x in rng.sample(range(1, 129), 3 + i % 3)]
        mu = -.25 if shifted else 0.
        yield "ordinary", sample([y + mu for y in ys], rng.randint(1, 8)/2,
                                 rng.randint(1, 8)/2, mu), None

    for i in range(12):
        u = rng.randint(1, 1024)/32
        v = math.nextafter(u, math.inf)
        yield "adjacent", sample([u, u, v], 2., 1.), None
        xs = [u / 2, u * 2] * (1 + i % 2)
        rng.shuffle(xs)
        yield "reflection", sample(xs, 1., 1.), None


def main(exe, jobs=1):
    rng = random.Random(4516973)
    cases = list(cauchy(rng))
    for family in sorted(ASYM):
        cases.extend(rectangles(family, rng))
    lines = [encode_request(q) for _, q, _ in cases]
    batch = b"".join(lines)
    print(len(lines), "requests,", len(set(lines)), "unique,", sha256(batch).hexdigest(), flush=True)
    out, _ = run([exe], batch)
    tally = defaultdict(Counter)
    pairs, statuses = [], []
    for (group, q, expected), line, raw in zip(cases, lines, out.splitlines(keepends=True), strict=True):
        c = decode_certificate(raw, q)
        if encode_certificate(c) != raw or expected and c.status != expected:
            raise AssertionError((group, q, expected, raw))
        tally[q.family, group][c.status] += 1
        pairs.append(line + raw)
        statuses.append(c.status)
    for key, counts in sorted(tally.items()):
        print(*key, dict(counts))
    print("producer", Counter(statuses), flush=True)
    # Interleave families so that expensive rectangle checks are shared.
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        shards = pool.map(replay, (pairs[i::jobs] for i in range(jobs)))
        answers = [None]*len(pairs)
        for i, (verdicts, _) in enumerate(shards):
            answers[i::jobs] = verdicts
    failures = 0
    for data, status, accepted in zip(pairs, statuses, answers, strict=True):
        if accepted != (status != "defer"):
            failures += 1
            print("unexpected verdict", data.decode(), file=sys.stderr)
    print("Lean accepted", sum(answers), "unexpected verdicts", failures)
    if failures:
        raise AssertionError("mismatch")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs)
