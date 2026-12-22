"""Vary the excesses, sample order and held shapes in the scalar U1 checker."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from hashlib import sha256
import math
from pathlib import Path
import sys

from campaign import replay
from check_bridge import pair, run
from stress_shapes import cases, reference, request, word
from wire import Box, Certificate, decode_certificate, encode_certificate, encode_request


def samples():
    for (e, _), a, b, q in cases():
        if e not in (-1074, -1000, -32, -5, 80, 1024):
            continue
        for xs in ((.75, 5.25), (5.25, .75), (.5, 1.), (2., .5),
                   (1., math.nextafter(1., 2.)), (2.**-512, 2.**512),
                   (math.ulp(0.), sys.float_info.max)):
            f = q.family
            holds = [a, b] if f in {"fpareto", "gb2"} else [b if f == "invburr" else a]
            mu = 0.
            if f in {"fpareto", "pareto4"}:
                mu = -min(xs)/2
                holds.append(mu)
            data = [x + mu for x in xs]
            yield request(f, data, *holds), reference(a, b, *data, mu)


def main(exe, jobs, producer_only):
    rows = list(samples())
    batch = b"".join(encode_request(q) for q, _ in rows)
    print(len(rows), "requests", sha256(batch).hexdigest())
    out, _ = run([exe], batch)
    counts = Counter()
    pairs, expected, altered = [], [], []
    seen = set()
    for (q, words), line in zip(rows, out.splitlines(keepends=True), strict=True):
        c = decode_certificate(line, q)
        if encode_certificate(c) != line:
            raise AssertionError(q)
        if c.status == "ok":
            if words != (c.first, c.second):
                raise AssertionError((q, words, c.first, c.second))
            counts[c.mode] += 1
            if c.mode == "asymgeneral" and q.family not in seen:
                seen.add(q.family)
                left, right = c.pair_logs
                zero = Box(0, 0)
                altered.extend([pair(replace(c, pair_logs=(right, left))),
                                pair(replace(c, pair_logs=(zero, right))),
                                pair(replace(c, pair_logs=(left, zero))),
                                pair(replace(c, first=c.first ^ 1)),
                                pair(replace(c, second=c.second ^ 1)),
                                pair(replace(c, request=replace(q, words=(q.words[0],)*2)))])
        elif c.status == "poweroverflow":
            if words[0] != word(math.inf):
                raise AssertionError((q, words))
            counts[c.status] += 1
            if q.fixed != word(math.ulp(0.)):
                # Widen the adjacent pair. The same shape now gives a finite power.
                wider = replace(q, words=(q.words[0], word(2.)))
                altered.append(pair(replace(c, request=wider)))
        elif c.status in ("scaleoverflow", "scalezero"):
            high = c.status == "scaleoverflow"
            if words != (c.first, word(math.inf) if high else 0):
                raise AssertionError((q, words, c))
            counts[c.status] += 1
            opposite = "scalezero" if high else "scaleoverflow"
            altered.extend([pair(replace(c, status=opposite)),
                            pair(replace(c, first=c.first ^ 1))])
        else:
            raise AssertionError((q, c.status))
        pairs.append(pair(c))
        expected.append(True)
    if (counts["poweroverflow"], counts["scaleoverflow"], counts["scalezero"]) != (56, 18, 8):
        raise AssertionError(("lost coverage", counts))
    # The overflow proof works beyond pairs. Check classification priority.
    tiny = math.ulp(0.)
    controls = [([tiny, 1., sys.float_info.max], tiny, "poweroverflow"),
                ([1., math.nextafter(1., 2.)], 2.**-972, "poweroverflow"),
                ([1., 1., 1.], tiny, "unbounded"), ([0., 2.], tiny, "invalid"),
                ([1., math.inf], tiny, "defer"), ([.5, 2.], 1., "ok")]
    reqs = [request("burr", xs, hold) for xs, hold, _ in controls]
    raw, _ = run([exe], b"".join(map(encode_request, reqs)))
    for q, (_, _, status), line in zip(reqs, controls, raw.splitlines(keepends=True), strict=True):
        c = decode_certificate(line, q)
        if c.status != status:
            raise AssertionError((q, status, c.status))
        pairs.append(pair(c))
        expected.append(status != "defer")
        if status != "poweroverflow":
            altered.append(pair(Certificate(q, "poweroverflow")))
    print(counts, len(altered), "alterations", flush=True)
    pairs.extend(altered)
    expected.extend([False]*len(altered))
    if producer_only:
        return
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        answers = [None] * len(pairs)
        for i, (verdicts, _) in enumerate(pool.map(replay, (pairs[i::jobs] for i in range(jobs)))):
            answers[i::jobs] = verdicts
    failures = [i for i, (a, b) in enumerate(zip(answers, expected, strict=True)) if a != b]
    print("Lean accepted", sum(answers), "unexpected verdicts", len(failures))
    if failures:
        raise AssertionError(failures)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only)
