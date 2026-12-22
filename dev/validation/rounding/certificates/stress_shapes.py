"""Two-level fits over extreme held shapes. See stress_shapes.md."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from functools import lru_cache
from hashlib import sha256
from pathlib import Path
import sys

from mpmath import mp

from campaign import replay
from check_bridge import pair, run
from check_six import request, word
from wire import ASYM, Box, decode_certificate, encode_certificate, encode_request


def cases():
    for e in (-1074, -1000, -64, -32, -8, -5, -4, -3, -2, 2, 8, 16, 20,
              24, 32, 40, 48, 56, 64, 80, 100, 128, 500, 1000, 1024):
        value = 2.**e if e < 1024 else sys.float_info.max
        for family in sorted(ASYM):
            two = family in {"gb2", "fpareto"}
            shifted = family in {"pareto4", "fpareto"}
            for equal in ([False, True] if two else [False]):
                a, b = value, value if equal else 1.
                holds = [a, b] if two else [a]
                if family == "invburr":
                    a, b = b, a
                if shifted:
                    holds.append(1.)
                xs = [1.5, 3.] if shifted else [.5, 2.]
                yield (e, equal), a, b, request(family, xs, *holds)


@lru_cache(None)
def root(a, b):
    # h = k times half the log range. The scalar score is strictly decreasing.
    with mp.workdps(100):
        a, b = mp.mpf(a), mp.mpf(b)
        lo = max(1/a, 1/b)
        hi = 2 * max(lo, mp.sqrt(1/a + 1/b))
        for _ in range(240):
            h = (lo + hi) / 2
            if mp.atanh(1/(a*h)) + mp.atanh(1/(b*h)) > h:
                lo = h
            else:
                hi = h
        return h


def reference(a, b, x=.5, y=2., minimum=0.):
    with mp.workdps(100):
        h = root(a, b)
        a, b = mp.mpf(a), mp.mpf(b)
        u, v = sorted(mp.log(mp.mpf(z) - minimum) for z in (x, y))
        k = 2*h/(v-u)
        if a == b:
            c = (u+v)/2
        elif a < b:
            c = u - mp.log((b-1/h)/(a+1/h))/k
        else:
            c = v - mp.log((b+1/h)/(a-1/h))/k
        return word(float(k)), word(float(mp.exp(c)))


def main(exe, jobs, producer_only, baseline):
    samples = list(cases())
    lines = [encode_request(q) for _, _, _, q in samples]
    batch = b"".join(lines)
    print(len(lines), "requests,", len(set(lines)), "unique,", sha256(batch).hexdigest())
    out, _ = run([exe], batch)
    pairs, proposed, altered = [], [], []
    missing = []
    counts = Counter()
    for (label, a, b, q), line, raw in zip(samples, lines, out.splitlines(keepends=True), strict=True):
        cert = decode_certificate(raw, q)
        if encode_certificate(cert) != raw or cert.status not in {"ok", "poweroverflow", "defer"}:
            raise AssertionError((label, q, raw))
        expected = reference(a, b)
        if cert.status == "ok" and (cert.first, cert.second) != expected:
            raise AssertionError((label, q, expected, cert.first, cert.second))
        if cert.status == "defer":
            print("defer", q.family, label, "reference words", *expected)
        e, _ = label
        if cert.status == "poweroverflow" and e != -1074:
            raise AssertionError((q, "unexpected overflow"))
        if not baseline and e == -1074:
            if cert.status != "poweroverflow":
                missing.append((label, q.family))
            changed = replace(q, fixed=word(1.), threshold=word(1.) if q.family in
                              {"gb2", "fpareto"} else q.threshold)
            altered.append(pair(replace(cert, request=changed)))
        if not baseline and e != -1074:
            if cert.status != "ok":
                missing.append((label, q.family))
            elif q.family == "gb2" and label in ((8, False), (64, False), (128, True)):
                altered.extend([pair(replace(cert, first=cert.first ^ 1)),
                                pair(replace(cert, second=cert.second ^ 1)),
                                pair(replace(cert, faces=cert.faces[:4] + (cert.faces[0],)*4))])
            elif q.family == "gb2" and label in ((-1000, False), (80, False), (1024, True)):
                h, t = cert.z
                zero = Box(0, 0)
                altered.extend([pair(replace(cert, first=cert.first ^ 1)),
                                pair(replace(cert, second=cert.second ^ 1)),
                                pair(replace(cert, z=(zero, t))),
                                pair(replace(cert, z=(h, Box(1, 1)))),
                                pair(replace(cert, scale_box=zero)),
                                pair(replace(cert, exponent=cert.exponent + 1)),
                                pair(replace(cert, request=replace(q, words=q.words[::-1])))])
        counts[q.family, cert.status] += 1
        pairs.append(line + raw)
        proposed.append(cert.status != "defer")
    print(counts)
    print(sum(v for (_, status), v in counts.items() if status == "ok"),
          "pairs matching numerical controls", flush=True)
    if missing:
        raise AssertionError(("lost coverage", missing))
    if producer_only:
        return
    pairs.extend(altered)
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        answers = [None] * len(pairs)
        for i, (verdicts, _) in enumerate(pool.map(replay, (pairs[i::jobs] for i in range(jobs)))):
            answers[i::jobs] = verdicts
    failures = [(label, q.family) for (label, _, _, q), ok, accepted
                in zip(samples, proposed, answers[:len(samples)], strict=True) if accepted != ok]
    if any(answers[len(samples):]):
        raise AssertionError("accepted a corrupted certificate")
    print("Rejected alterations", len(altered))
    print("Lean accepted", sum(answers), "unexpected verdicts", len(failures))
    if failures:
        raise AssertionError(failures)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true")
    parser.add_argument("--baseline", action="store_true", help="allow historical deferrals")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only, args.baseline)
