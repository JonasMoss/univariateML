"""Replay the joint Cauchy disk and five held-shape rectangle producers.

Use the same Lean environment and producer executable as check_bridge.py.
Expected words use CauchyDiskChecks.lean, AsymmetricPublicChecks.lean
and independent high-precision calculations described below.
"""
import argparse
from collections import Counter
from dataclasses import replace
import math
import sys
from pathlib import Path

from check_bridge import pair, run, verify
from check_rational import word
from wire import Box, Request, decode_certificate, encode_certificate, encode_request


def request(family, xs, *holds):
    return Request(family, tuple(map(word, xs)), *map(word, holds))


def fixtures():
    x = [-2., -1., 1., 2., 3.]
    m, s = 0x3ff274e89e587db4, 0x3ff5bc029c33a365
    yield request("cauchy", x), (m, s)
    yield request("cauchy", [-t for t in x]), (m + 2**63, s)
    # Reflection fixes location at positive zero, and scale is sqrt(2).
    yield request("cauchy", [2., -2., 1., -1.]), (0, 0x3ff6a09e667f3bcd)
    y, shifted = [.5, 2.], [1.5, 3.]
    k, scale = 0x3fff148944ee85fa, 0x3ffb0cb62a6ff95e
    yield request("gb2", y, 2., 1.), (k, scale)
    yield request("fpareto", shifted, 2., 1., 1.), (k, scale)
    yield request("burr", y, 2.), (k, scale)
    yield request("pareto4", shifted, 2., 1.), (k, scale)
    yield request("invburr", y, 2.), (k, 0x3fe2ed9b6e7bcd9f)

    # Equal counts at scale/2 and 2*scale give t = k log 2 and
    # A*t*tanh(t/2) = 1. Words from 90-digit decimal bisection.
    sym = (0x4001d03447ea04d2, word(1.))
    yield request("gb2", y, 1., 1.), sym
    yield request("fpareto", shifted, 1., 1., 1.), sym
    yield request("burr", y[::-1], 1.), sym
    yield request("pareto4", shifted, 1., 1.), sym
    yield request("invburr", y, 1.), sym
    yield request("gb2", [4., 1., 4., 1.], 2., 2.), (0x3ff8171516e3e39f, word(2.))

    # Independent 90-digit scores, see the asymmetric research note.
    near = [1., math.nextafter(1., 2.), 1.]
    wide = [2.**-80, 1., 2.**80]
    for family in ("gb2", "fpareto", "burr", "pareto4", "invburr"):
        inv = family == "invburr"
        holds = (2., 1.) if family in ("gb2", "fpareto") else (2.,)
        has_shift = family in ("fpareto", "pareto4")
        near_words = ((0x434a99f47b6be54e, word(1.)) if inv else
                      (0x43454aad0d4b9b34, word(math.nextafter(1., 2.))))
        wide_words = (0x3f9eda6575e7b34e, 0x3cf7f1b3d239453b if inv else 0x42e562126a1679bf)
        if has_shift:
            yield request(family, [y - .25 for y in near], *holds, -.25), near_words
            # Preserve a representable gap, then check the original trial
            # where the first observation rounds to the minimum.
            mu = -2.**-81
            yield request(family, [y + mu for y in wide], *holds, mu), wide_words
            yield request(family, [y - .25 for y in wide], *holds, -.25), "invalid"
        else:
            yield request(family, near, *holds), near_words
            yield request(family, wide, *holds), wide_words

    yield request("cauchy", [0., -0., 1., 2.]), "unattained"
    yield request("cauchy", [2., 1., 3., 2.]), "unattained"
    yield request("cauchy", [2., 1., 2., 1.]), "multiple"
    yield request("cauchy", [0., 1.]), "multiple"
    yield request("cauchy", [0., -0., 1.]), "unbounded"
    yield request("cauchy", [3.]), "unbounded"
    yield request("burr", [-1., 2.], 2.), "invalid"
    yield request("pareto4", shifted, 2., 1.5), "invalid"

    yield request("burr", [1., 1.], 2.), "unbounded"
    yield request("pareto4", [-0., 0.], 2., -1.), "unbounded"

    # Symmetric three-level Cauchy scale equals spacing / sqrt(3).
    tiny, big = math.ulp(0.), sys.float_info.max
    yield request("cauchy", [0., tiny, 2*tiny]), (1, 1)
    yield request("cauchy", [-big, 0., big]), (0, 0x7fe279a74590331c)

    # Exact Cauchy midpoint ties in both directions. Scale is sqrt(3)/2 ulps.
    for start, even in ((1, 2), (2, 4)):
        yield request("cauchy", [(start+i)*tiny for i in range(4)]), (even, 1)

    # Rounding the normalized scale first would give min normal on restoration.
    boundary = [(2**52+j)*tiny for j in (-1, 0, 1)]
    yield request("invburr", boundary, 2.), (4844390440477984686, 2**52-1)
    yield request("invburr", [math.ldexp(x, 1023) for x in boundary], 2.), (
        4844390440477984686, word(math.nextafter(2., 0.)))

    # Independent high-precision roots of the two scores.
    spread = [2.**-1000, 1., 2.**1000]
    yield request("gb2", spread, 2., 1.), (0x3f63bef9413820d6, 0x64fa89b5354947e2)
    yield request("invburr", spread, 2.), (0x3f63bef9413820d6, 0x1ae34b0ba45fee70)
    yield request("fpareto", spread, 2., 1., -spread[0]), (0x3f63c10e293d2cbd, 0x64faeeb9168237a3)
    yield request("gb2", [5.625, 6.5625, .375], 2., 3.), (0x3fe6ab5507402f1d, 0x3ff45242ee8af8d7)

    # A deferral carries no likelihood classification.
    yield request("cauchy", [1., 2., math.inf]), "defer"
    yield request("gb2", y, -1., 1.), "defer"
    yield request("fpareto", shifted, 2., 1., math.nan), "defer"
    yield request("pareto4", [0., math.inf], 2., 1.5), "defer"
    yield request("invburr", y, 0.), "defer"


BAD = [b"U1 gb2 1 0 1", b"U1 fpareto 1 0 1 2", b"U1 fpareto 1 0 1 2 3 4",
       b"U1 pareto4 1 0 1", b"U1 burr 1 0 01", b"U1 cauchy 1 0 1"]


def produce(exe):
    cases = list(fixtures())
    batch = b"".join(s + b"\n" for s in BAD) + b"".join(encode_request(r) for r, _ in cases)
    out, _ = run([exe], batch)
    lines = out.splitlines(keepends=True)
    if lines[:len(BAD)] != [b"error\n"] * len(BAD):
        raise AssertionError("producer accepted malformed request")
    records = []
    for (req, expected), line in zip(cases, lines[len(BAD):], strict=True):
        c = decode_certificate(line, req)
        found = (c.first, c.second) if c.status == "ok" else c.status
        if expected != found or encode_certificate(c) != line:
            raise AssertionError((req, expected, line))
        records.append(c)
    print("producer", Counter(c.status for c in records), "malformed", len(BAD))
    return records


def alterations(records):
    seen = set()
    for c in records:
        r = c.request
        if c.exponent is not None:
            yield "wrong scale exponent", pair(replace(c, exponent=0 if c.exponent else 1))
            yield "altered scale word", pair(replace(c, second=c.second ^ 2))
            prefix = " ".join(map(str, (c.mode, *c.levels)))
            marker = f" {prefix} {c.exponent} ".encode()
            for bad in ("-1075", "1024", "-0", "01"):
                yield "invalid exponent", pair(c).replace(marker, f" {prefix} {bad} ".encode())
        if r.family == "cauchy":
            for status in ("unbounded", "multiple", "unattained"):
                if status != c.status:
                    raw = encode_request(r)
                    yield "wrong mass outcome", raw + raw[:-1] + b" " + status.encode() + b"\n"
        if c.status == "unbounded" and r.family != "cauchy":
            varied = replace(r, words=(word(1.), word(math.nextafter(1., 2.))))
            yield "varying data", pair(replace(c, request=varied))
        if c.status == "invalid":
            good = replace(r, words=(word(2.), word(3.)))
            yield "positive excess", pair(replace(c, request=good))
            yield "extra token", pair(c)[:-1] + b" 0\n"
        if c.mode == "asym2fine":
            yield "wrong reduced grid", pair(c).replace(b" asym2fine ", b" asym2 ")
        if r.family == "cauchy" and r.words in ((1, 2, 3, 4), (2, 3, 4, 5)):
            yield "odd midpoint", pair(replace(c, first=3))
        if c.mode == "disk" and c.first == 0:
            yield "negative zero center", pair(replace(c, first=word(-0.)))
            wrong = replace(r, words=(word(3.), *r.words[1:]))
            yield "broken reflection", pair(replace(c, request=wrong))
        if c.mode == "asymfine" and r.family == "burr":
            yield "wrong grid", pair(c).replace(b" asymfine ", b" asym ")
            yield "altered power", pair(replace(c, first=c.first ^ 1))
        if c.status != "ok" or r.family in seen:
            continue
        seen.add(r.family)
        for field in ("first", "second"):
            yield field, pair(replace(c, **{field: getattr(c, field) ^ 1}))
        for field in ("fixed", "threshold", "third"):
            value = getattr(r, field)
            if value is None:
                continue
            changed = replace(r, **{field: value ^ 1})
            yield "stale hold", encode_request(changed) + encode_certificate(c)
            bad = replace(r, **{field: word(math.inf)})
            yield "nonfinite hold", pair(replace(c, request=bad))
        if c.mode == "disk":
            m, s, _, u, v = c.disk
            yield "radius", pair(replace(c, disk=(m, s, 10**50, u, v)))
            yield "moment", pair(replace(c, disk=(*c.disk[:4], 0)))
            wrong = replace(r, words=(r.words[0],)*len(r.words))
            yield "half mass", pair(replace(c, request=wrong))
        elif r.family == "fpareto":
            zero = Box(0, 0)
            for field in ("scale_box", "c", "k"):
                yield field, pair(replace(c, **{field: zero}))
            yield "log excess", pair(replace(c, z=(zero, *c.z[1:])))
            for i in range(0, len(c.faces), len(r.words)):
                bad_faces = c.faces[:i] + (zero,) + c.faces[i+1:]
                yield "face", pair(replace(c, faces=bad_faces))
            yield "changed minimum", pair(replace(c, request=replace(r, third=word(0.))))
    for raw in BAD:
        yield "malformed", raw + b"\n" + raw + b" defer\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    records = produce(args.producer.resolve())
    if not args.producer_only:
        rows = [(c.request.family, pair(c), b"accept\n" if c.status != "defer" else b"reject\n")
                for c in records]
        rows.extend((name, data, b"reject\n") for name, data in alterations(records))
        rows.append(("recovery", pair(records[0]), b"accept\n"))
        verify("Cauchy and asymmetric", rows)


if __name__ == "__main__":
    main()
