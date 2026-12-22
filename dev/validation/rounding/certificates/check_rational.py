"""Check all eight U1 rational searches against exact fixtures and Lean.

Run with the same Lean environment and producer as check_bridge.py.
"""
import argparse
from dataclasses import replace
import math
from pathlib import Path
import sys

from check_bridge import bits, pair, run, verify
from wire import Certificate, Request, decode_certificate, encode_certificate, encode_request


def word(x):
    return int(bits(x), 16)


def fixtures():
    h, top = math.ulp(0.), sys.float_info.max
    # Each tuple gives the model, sample, holds, then expected outputs and domain flag.
    yield "cauchy_scale", [1., 16.], [0.], (4., 1)
    yield "hcauchy_scale", [3., 3.], [2.], (1., 1)
    yield "hcauchy", [3., 2., 3.], [], (2., float.fromhex("0x1.279a74590331cp-1"), 1)
    yield "lst_scale", [-1., 1.], [0., 4.], (1., 1)
    yield "std_sd", [-1., 1.], [0., 4.], (float.fromhex("0x1.6a09e667f3bcdp0"), 1)
    yield "ht_scale", [3., 3.], [2., .5], (1., 1)
    yield "ht", [3., 1.], [2.], (1., 1., 1)
    yield "fatigue", [1., 16.], [0.], (1.5, 4., 1)

    # Halfway to either even neighbor, including exact threshold subtraction.
    for k in [1, 3]:
        u = 1. + k*2.**-52
        yield "cauchy_scale", [1.], [-k*2.**-53], (1. if k == 1 else 1.+2.**-51, 1)
        yield "fatigue", [0., 8*u], [-u], (float.fromhex("0x1.279a74590331cp0"), 3*u, 1)
    yield "ht", [0., -0., h, h, h], [1.], (0., 0., 0)
    yield "hcauchy", [-0., h, h], [], (0., h, 1)
    yield "fatigue", [0., h], [-top], (0., top, 0)
    yield "fatigue", [top/2, top], [-top], "overflow"
    yield "lst_scale", [top], [-2.**970, 1.], "overflow"
    yield "hcauchy", [1., 2.], [], "unattained"
    yield "std_sd", [0., 0., 0., 1.], [0., 3.], "unattained"
    yield "ht_scale", [0., 1., 1.], [-0., .5], "unattained"
    yield "ht", [0., 0., 1.], [1.], "unbounded"
    yield "fatigue", [3., 3.], [1.], "unbounded"
    yield "cauchy_scale", [1., 1.], [1.], "unbounded"
    yield "hcauchy_scale", [-h, 1.], [0.], "invalid"
    yield "ht_scale", [1., 2.], [0., math.nan], "invalid"
    yield "lst_scale", [1., 2.], [math.inf, 3.], "invalid"
    yield "ht", [1., 2.], [-0.], "invalid"
    yield "std_sd", [1., 2.], [0., 2.], "invalid"
    yield "hcauchy", [math.nan, 0.], [], "invalid"
    yield "fatigue", [1., 2.], [1.], "invalid"
    yield "fatigue", [1., 2.], [-math.inf], "invalid"
    # The denominator product at the initial scale cut exceeds the native limb cap.
    yield "lst_scale", [top]*64, [0., h], "defer"


def expected():
    for family, sample, fixed, outcome in fixtures():
        req = Request(family, tuple(map(word, sample)), *map(word, fixed))
        if isinstance(outcome, str):
            yield Certificate(req, outcome)
        else:
            *values, flag = outcome
            yield Certificate(req, "ok", *map(word, values), flag=flag)


def malformed():
    return [b"U1 hcauchy 1 0 0", b"U1 ht 1 0", b"U1 ht_scale 1 0 0",
            b"U1 std_sd 1 0 0 0 0", b"U1 lst_scale 1 0 0 00", b"U1 fatigue 1 0"]


def produce(exe):
    cases = list(expected())
    bad = [s + b"\n" for s in malformed()]
    batch = b"".join(bad + [encode_request(c.request) for c in cases])
    output, _ = run([exe], batch)
    rows = output.splitlines(keepends=True)
    if rows[:len(bad)] != [b"error\n"] * len(bad):
        raise AssertionError("producer accepted malformed requests")
    for c, row in zip(cases, rows[len(bad):], strict=True):
        if decode_certificate(row, c.request) != c or encode_certificate(c) != row:
            raise AssertionError((c, row))
    print(f"Rational searches matched {len(cases)} outcomes and rejected {len(bad)} malformed requests")
    return cases


def alterations(records):
    seen = set()
    for c in records:
        req = c.request
        if c.status != "ok":
            if c.status != "defer":
                wrong = "unbounded" if c.status == "invalid" else "invalid"
                yield "status", pair(Certificate(req, wrong))
            continue
        if req.family == "ht" and req.words[0] == 0:
            changed = replace(req, words=(word(-0.), *req.words[1:]))
            yield "signed zero input", encode_request(changed) + encode_certificate(c)
            yield "signed zero threshold", pair(replace(c, first=word(-0.)))
            yield "underflow flag", pair(replace(c, flag=1))
        if req.family in seen:
            continue
        seen.add(req.family)
        for field in ("first", "second"):
            value = getattr(c, field)
            if value is not None:
                yield field, pair(replace(c, **{field: value ^ 1}))
        yield "domain", pair(replace(c, flag=1-c.flag))
        yield "false escape", pair(Certificate(req, "unbounded"))
        for field in ("fixed", "threshold"):
            value = getattr(req, field)
            if value is not None:
                # Bind even changes that leave the MLE invariant.
                changed = replace(req, **{field: value ^ 1})
                yield field, encode_request(changed) + encode_certificate(c)
                invalid = replace(req, **{field: word(math.inf)})
                yield "bad hold", pair(replace(c, request=invalid))
    for raw in malformed():
        yield "malformed", raw + b"\n" + raw + b" invalid\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    records = produce(args.producer.resolve())
    if not args.producer_only:
        rows = [(c.request.family, pair(c), b"reject\n" if c.status == "defer" else b"accept\n")
                for c in records]
        rows.extend((name, data, b"reject\n") for name, data in alterations(records))
        rows.append(("recovery", pair(records[0]), b"accept\n"))
        verify("rational", rows)


if __name__ == "__main__":
    main()
