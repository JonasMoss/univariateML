"""Replay two-level fits with repeated observations and independent log-odds controls."""
import argparse
from collections import Counter
from dataclasses import replace
from functools import lru_cache
import math
from pathlib import Path
import sys

from mpmath import mp

from campaign import replay
from check_bridge import pair, run
from check_six import request, word
from wire import ASYM, decode_certificate, encode_certificate, encode_request


@lru_cache(None)
def solve(a, b, low, high):
    # Solve directly for the standardized full gap by subtracting log odds.
    # Unlike the C++ proposal this never evaluates a tanh or clears products.
    m, n = mp.mpf(low), mp.mpf(high)
    left, right = (m+n)/m, (m+n)/n
    lo = max(left/b, right/a)
    hi = 2*lo

    def residual(g):
        return (mp.log((b+right/g)/(a-right/g)) -
                mp.log((b-left/g)/(a+left/g)) - g)

    while residual(hi) > 0:
        hi *= 2
    for _ in range(240):
        mid = (lo+hi)/2
        if residual(mid) > 0:
            lo = mid
        else:
            hi = mid
    return (lo+hi)/2


def reference(a, b, low, high, x, y, mu):
    with mp.workdps(110):
        a, b = mp.mpf(a), mp.mpf(b)
        gap = solve(a, b, low, high)
        u, v = (mp.log(mp.mpf(w)-mu) for w in (x, y))
        k = gap/(v-u)
        # Use the response further from its singularity.
        if high*a <= low*b:
            r = -(low+high)/(low*gap)
            c = u - mp.log((b+r)/(a-r))/k
        else:
            r = (low+high)/(high*gap)
            c = v - mp.log((b+r)/(a-r))/k
        return word(float(k)), word(float(mp.exp(c)))


def cases():
    for family in sorted(ASYM):
        for shape, x, y in [(3., .75, 5.25), (1., 1., math.nextafter(1., 2.)),
                            (2.**-32, .5, 2.), (2.**80, 2.**-512, 2.**512),
                            (2.**-5, math.ulp(0.), sys.float_info.max)]:
            a, b = (1., shape) if family == "invburr" else (shape, 1.)
            holds = [a, b] if family in ("fpareto", "gb2") else [shape]
            mu = 0.
            if family in ("fpareto", "pareto4"):
                mu = -x/2
                holds.append(mu)
            x, y = x+mu, y+mu
            for low, high in [(1, 2), (2, 1), (3, 5), (1, 63), (63, 1)]:
                data = [y] + [x]*low + [y]*(high-1)
                yield request(family, data, *holds), reference(a, b, low, high, x, y, mu)


def main(exe, producer_only):
    rows = list(cases())
    raw, _ = run([exe], b"".join(encode_request(q) for q, _ in rows))
    counts = Counter()
    valid, altered = [], []
    seen = set()
    for (q, expected), line in zip(rows, raw.splitlines(keepends=True), strict=True):
        c = decode_certificate(line, q)
        counts[c.mode, c.status] += 1
        if c.status == "defer":
            print("defer", q.family, q.fixed, len(q.words))
            continue
        if encode_certificate(c) != line:
            raise AssertionError(c)
        scale = {"scalezero": 0, "scaleoverflow": word(math.inf)}.get(c.status, c.second)
        if (c.first, scale) != expected:
            raise AssertionError((q, expected, c.first, scale))
        valid.append(pair(c))
        if c.levels and (q.family, c.status) not in seen:
            seen.add((q.family, c.status))
            x, y = c.levels
            altered.extend([pair(replace(c, levels=(y, x))),
                            pair(replace(c, first=c.first ^ 1)),
                            pair(replace(c, request=replace(q, words=(x, *q.words[1:])))),
                            pair(replace(c, request=replace(q, words=(word(7.), *q.words[1:]))))])
            if c.status == "ok":
                altered.append(pair(replace(c, second=c.second ^ 1)))
            else:
                other = "scalezero" if c.status == "scaleoverflow" else "scaleoverflow"
                altered.append(pair(replace(c, status=other)))
    print(counts, len(altered), "alterations", flush=True)
    if counts != {("asymlevels", "ok"): 80, ("levelsboundary", "scaleoverflow"): 24,
                  ("levelsboundary", "scalezero"): 21} or len(altered) != 75:
        raise AssertionError("missing certificates")
    if not producer_only:
        answers, _ = replay(valid + altered)
        expected = [True]*len(valid) + [False]*len(altered)
        failures = [i for i, (a, b) in enumerate(zip(answers, expected, strict=True)) if a != b]
        print("Lean accepted", sum(answers), "unexpected verdicts", failures)
        if failures:
            raise AssertionError(failures)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    main(args.producer.resolve(), args.producer_only)
