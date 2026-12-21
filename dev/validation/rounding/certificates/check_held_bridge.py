"""Replay U1 held profiles, including exact logistic reflection and false claims.

Use the same environment as check_bridge.py and pass the producer executable.
"""
import argparse
import math
import sys
from dataclasses import replace
from fractions import Fraction
from pathlib import Path

from check_bridge import pair, run, verify
from check_held_pair import REAL, REFLECTION, samples, word
from verifier import decode
from wire import Box, Certificate, Request, decode_certificate, encode_certificate, encode_request


def request(family, free, fixed, mu, xs):
    if family in REAL:
        parameter = "location" if free == 0 else "scale"
    else:
        parameter = "scale" if free == 0 else "shape"
    return Request(f"{family}_{parameter}", tuple(map(word, xs)), word(fixed),
                   word(mu) if family == "frechet" else None)


def cases():
    for case in samples():
        yield request(*case), "ok"
    h, m = math.ulp(0.), sys.float_info.max
    for xs in [*REFLECTION, (-h, 0.), (h, 0.), (m, m), (m, -m), (3.,)]:
        yield request("logistic", 0, 1.25, 0., xs), "ok"
    # No finite shape estimate, invalid spread, and a zero excess.
    yield request("weibull", 2, 1., 0., (1., 1.)), "defer"
    yield request("logistic", 0, 0., 0., (1., 2.)), "defer"
    yield request("frechet", 0, 1., 1., (1., 2.)), "defer"


def malformed(req):
    line = encode_request(req)[:-1]
    yield line.rsplit(b" ", 1)[0]
    yield line + b" 0"


def produce(exe):
    tests = list(cases())
    lines = [encode_request(req) for req, _ in tests]
    bad = [line for req, _ in tests for line in malformed(req)]
    batch = b"".join(lines) + b"".join(line + b"\n" for line in bad)
    output, elapsed = run([exe], batch)
    rows = output.splitlines(keepends=True)
    if rows[len(tests):] != [b"error\n"] * len(bad):
        raise AssertionError("producer failed held parameter arity checks")
    records = []
    for (req, expected), row in zip(tests, rows[:len(tests)], strict=True):
        c = decode_certificate(row, req)
        if c.status != expected or encode_certificate(c) != row:
            raise AssertionError((req, expected, row))
        records.append(c)
    print(f"producer: {len(records)} records, {len(bad)} malformed requests, "
          f"{len(output)} output bytes, {elapsed:.3f}s")
    return records


def valid(records):
    # The two adjacent samples have opposite midpoint parity. Also check
    # signed underflow, canonical exact zero and a sum above binary64 range.
    cuts = set()
    for i, c in enumerate(records):
        if c.status == "defer":
            continue
        req = c.request
        if req.family == "logistic_location":
            xs = [Fraction(decode(f"{w:016x}")) for w in req.words]
            if len({a + b for a, b in zip(xs, reversed(xs))}) == 1:
                expected = word(float((xs[0] + xs[-1]) / 2))
                if c.mode != "reflect" or c.first != expected:
                    raise AssertionError((req, expected, c.first, c.mode))
        if c.mode == "cuts":
            cuts.add(req.family)
        yield f"{req.family} {i}", pair(c), b"accept\n"
    if len(cuts) != 10:
        raise AssertionError(("missing cut witnesses", cuts))


def attacks(c):
    req = c.request
    if c.status == "defer":
        yield "defer", c
        return
    yield "invalid hold", replace(c, request=replace(req, fixed=word(math.inf)))
    if req.threshold is not None:
        yield "zero excess", replace(c, request=replace(req, threshold=req.words[0]))
    if c.mode == "reflect":
        if c.first in (word(0.), word(-0.)):
            yield "zero sign", replace(c, first=c.first ^ (1 << 63))
        elif len(req.words) == 2 and req.words[1] == req.words[0] + 1:
            yield "odd midpoint", replace(c, first=next(w for w in req.words if w % 2))
        else:
            yield "wrong center", replace(c, first=c.first ^ 1)
        if len(req.words) > 2:
            moved = (req.words[1], req.words[0], *req.words[2:])
            if moved != req.words:
                yield "broken reverse pairing", replace(c, request=replace(req, words=moved))
        return
    for delta in (-1, 1):
        yield f"word {delta:+}", replace(c, first=c.first + delta)
    zero = Box(0, 0)
    yield "lower exp", replace(c, e_lower=(zero, *c.e_lower[1:]))
    yield "upper exp", replace(c, e_upper=(*c.e_upper[:-1], zero))
    if c.z:
        wrong = Box(1, 1)
        yield "observation log", replace(c, z=(wrong, *c.z[1:]))
        yield "lower center", replace(c, lower=wrong)
        yield "upper center", replace(c, upper=wrong)
    if req.family == "logistic_location":
        yield "spurious symmetry", Certificate(req, "ok", c.first, flag=1, mode="reflect")


def negatives(records):
    for i, c in enumerate(records):
        req = c.request
        for name, bad in attacks(c):
            yield f"{req.family} {i} {name}", pair(bad), b"reject\n"
    # Keep valid payloads when changing arity and mode. A substituted
    # positive spread leaves the reflected center mathematically unchanged.
    for family in ("logistic_location", "frechet_shape"):
        c = next(c for c in records if c.request.family == family)
        req = c.request
        raw = encode_certificate(c)
        line = encode_request(req)
        suffix = raw[len(line):]
        for bad in malformed(req):
            yield family + " arity", bad + b"\n" + bad + b" " + suffix, b"reject\n"
        bad_flag = raw.replace(b" 1 " + c.mode.encode(), b" 0 " + c.mode.encode())
        yield family + " flag", line + bad_flag, b"reject\n"
        yield family + " hold", encode_request(replace(req, fixed=word(2.))) + raw, b"reject\n"
        if c.mode == "reflect":
            # Reverse sums differ exactly, although both round to max.
            m = sys.float_info.max
            changed = request("logistic", 0, 1.25, 0., (m, m, math.ulp(0.), 0.))
            yield "rounded symmetry", pair(replace(c, request=changed, first=word(m / 2))), b"reject\n"
        if req.threshold is not None:
            changed = replace(req, threshold=word(0.))
            yield "threshold binding", encode_request(changed) + raw, b"reject\n"
            yield "wrong excess", pair(replace(c, request=changed)), b"reject\n"
            yield "foreign reflection", line + line[:-1] + b" ok 0 1 reflect\n", b"reject\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    records = produce(parser.parse_args().producer.resolve())
    verify("valid held", list(valid(records)))
    verify("altered held", list(negatives(records)))


if __name__ == "__main__":
    main()
