"""Verify profile brackets on three or more distinct log excesses."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from hashlib import sha256
import math
from pathlib import Path

from mpmath import mp

from campaign import replay
from check_bridge import pair, run
from check_six import request, word
from wire import ASYM, Box, decode_certificate, encode_certificate, encode_request


def samples():
    designs = [[1., 2., 3.], [1., 1.125, 1.25, 64.], [.125, .125, 1., 2., 1024.],
               [1., 2., 2., 2., 3., 4.], [1., 1.+2**-52, 1.+2**-51],
               [2.**-500, 1., 2.**500]]
    for a in [2., 5., 16., 64., 256., 4096., 65536., 2.**18, 2.**20, 2.**22, .25, .125, .0625]:
        for xs in designs:
            yield request("burr", xs, a), xs, a, 1., 0.
    for f in sorted(ASYM - {"burr"}):
        for xs in designs + [[1., 2., 3., 4.] * 16]:
            a, b = (1., 16.) if f == "invburr" else (16., 1.)
            holds = [16., 1.] if f in ("gb2", "fpareto") else [16.]
            mu = 0.
            if f in ("fpareto", "pareto4"):
                mu = -min(xs)/2
                holds.append(mu)
            data = [v+mu for v in reversed(xs)]
            yield request(f, data, *holds), data, a, b, mu


def reference(xs, a, b, mu):
    # Obtain a starting point by nested bisection in normalized coordinates.
    # No C++ output or certificate is used.
    with mp.workdps(100):
        logs = [mp.log(mp.mpf(x)-mu) for x in xs]
        base, span = min(logs), max(logs)-min(logs)
        y = [(z-base)/span for z in logs]
        data = list(map(float, y))

        def trial(k):
            lo, hi = math.log(b/a)-k, math.log(b/a)
            for _ in range(50):
                t = (lo+hi)/2
                r = [a-(a+b)/(1+math.exp(min(700, t+k*v))) for v in data]
                if sum(r) > 0:
                    hi = t
                else:
                    lo = t
            return t, k*sum(v*w for v, w in zip(data, r))-len(data)

        low, high = 0., 1.
        while trial(high)[1] < 0:
            high *= 2
        for _ in range(45):
            k = (low+high)/2
            t, score = trial(k)
            if score > 0:
                high = k
            else:
                low = k

        def scores(t, k):
            r = [a-(a+b)/(1+mp.exp(t+k*v)) for v in y]
            return sum(r), k*sum(v*w for v, w in zip(y, r))-len(y)

        t, k = mp.findroot(scores, (t, k), tol=mp.mpf("1e-85"))
        return word(float(k/span)), word(float(mp.exp(base-t*span/k)))


def main(exe, jobs, producer_only):
    rows = list(samples())
    batch = b"".join(encode_request(q) for q, *_ in rows)
    print(len(rows), sha256(batch).hexdigest(), flush=True)
    raw, _ = run([exe], batch)
    valid, altered, seen = [], [], set()
    counts = Counter()
    for i, ((q, *args), line) in enumerate(zip(rows, raw.splitlines(keepends=True), strict=True)):
        c = decode_certificate(line, q)
        counts[c.mode, c.status] += 1
        if c.mode not in ("asymprofile", "profileboundary"):
            print("other", i, c.mode, c.status)
            continue
        scale = {"scalezero": 0, "scaleoverflow": word(math.inf)}.get(c.status, c.second)
        if encode_certificate(c) != line or (c.first, scale) != reference(*args):
            raise AssertionError((i, q, c.first, scale))
        valid.append(pair(c))
        if (q.family, c.status) in seen:
            continue
        seen.add((q.family, c.status))
        zero = Box(0, 0)
        l, r = c.locations
        altered.extend([pair(replace(c, locations=(zero, r))), pair(replace(c, locations=(l, zero))),
                        pair(replace(c, first=c.first ^ 1)), pair(replace(c, c=zero)),
                        pair(replace(c, k=zero)), pair(replace(c, z=(zero, *c.z[1:])))
                        if q.words[0] != word(1.) else pair(replace(c, z=(*c.z[:-1], zero)))])
        for j in range(0, len(c.faces), len(q.words)):
            altered.append(pair(replace(c, faces=c.faces[:j]+(zero,)+c.faces[j+1:])))
        if c.status == "ok":
            altered.append(pair(replace(c, second=c.second ^ 1)))
        else:
            opposite = "scalezero" if c.status == "scaleoverflow" else "scaleoverflow"
            altered.append(pair(replace(c, status=opposite)))
    print(counts, len(altered), "alterations", flush=True)
    if len(valid) != len(rows):
        raise AssertionError("missing profile certificates")
    if producer_only:
        return
    pairs = valid + altered
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        answers = [None]*len(pairs)
        for i, (verdicts, _) in enumerate(pool.map(replay, (pairs[i::jobs] for i in range(jobs)))):
            answers[i::jobs] = verdicts
    failures = [i for i, ok in enumerate(answers) if ok != (i < len(valid))]
    print("Lean accepted", sum(answers), "unexpected verdicts", failures)
    if failures:
        raise AssertionError(failures)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only)
