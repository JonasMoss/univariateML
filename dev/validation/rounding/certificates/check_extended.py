"""Exercise the U1 extension against independent exact fixtures and Lean.

Use the same environment as check_bridge.py and pass the producer executable.
"""
import argparse
import math
import sys
from dataclasses import replace
from pathlib import Path

from check_bridge import bits, pair, run, verify
from check_gumbel_frechet import FRECHET, GUMBEL
from check_logistic_pair import LOG_LOGISTIC, LOGISTIC
from wire import Box, Certificate, Request, decode_certificate, encode_certificate, encode_request


def word(x):
    return int(bits(x), 16)


def int64(x):
    return x % (1 << 64)


def request(family, sample, fixed=None):
    obs = int64 if family in ("poisson", "geometric", "binomial", "negbinomial",
                             "discrete_laplace") else word
    hold = int64 if family in ("binomial", "discrete_laplace") else word
    return Request(family, tuple(map(obs, sample)), None if fixed is None else hold(fixed))


def exact():
    # Expected free coefficients in public order, followed by the domain flag.
    h, m = math.ulp(0.), sys.float_info.max
    lo, hi = -(1 << 63), (1 << 63) - 1
    up = math.nextafter(1., 2.)
    yield "halfnormal", (-1., 0., 1., 1.), None, (-1., 1.5, 1)
    yield "halfnormal", (-0., 0.), None, "unbounded"
    yield "halfnormal", (-m, m), None, "overflow"
    yield "normal_mean", (1., up), 2., (1., 1)
    yield "normal_mean", (up, math.nextafter(up, 2.)), 2., (math.nextafter(up, 2.), 1)
    yield "normal_mean", (-h, 0.), 1., (-0., 1)
    yield "normal_mean", (1.,), 0., "invalid"
    yield "normal_sd", (-1., 3.), 1., (2., 1)
    yield "normal_sd", (m,), -m, "overflow"
    yield "normal_sd", (2.,), 2., "unbounded"
    yield "halfnormal_center", (-2., 1.), 1., (-2., 1)
    yield "halfnormal_center", (-0., 0.), 1., (0., 1)
    yield "halfnormal_center", (1.,), math.inf, "invalid"
    yield "halfnormal_spread", (3.,), 1., (2., 1)
    yield "halfnormal_spread", (0., 1.), 1., "invalid"
    yield "laplace", (-1., 3.), 1., (2., 1)
    yield "laplace", (0., h), 0., (0., 0)
    yield "laplace", (m,), -(2.**970), "overflow"
    yield "exponential", (0., 4.), None, (.5, 1)
    yield "exponential", (0.,), None, "unbounded"
    yield "exponential", (h,), None, "overflow"
    yield "rayleigh", (3., 4.), None, (2.5, 1)
    yield "rayleigh", (0., 1.), None, "multiple"
    yield "rayleigh", (math.nan,), None, "invalid"
    yield "poisson", (hi,) * 64, None, (2.**63, 1)
    yield "poisson", (lo,), None, "invalid"
    yield "geometric", (0, 2), None, (.5, 1)
    yield "geometric", (-1,), None, "invalid"
    yield "binomial", (hi,), hi, (1., 1)
    yield "binomial", (0,), 0, "multiple"
    yield "binomial", (0,), -1, "invalid"
    yield "negbinomial", (0, 1), .5, (.5, 1)
    yield "negbinomial", (0,), 0., "multiple"
    yield "negbinomial", (1,), 0., "invalid"
    # D = 4 and n = 3 give the root 1/2 of D(1-p²) = 2np.
    yield "discrete_laplace", (-3, -1, 1), -1, (.5, 1)
    yield "discrete_laplace", (hi,), lo, (1., 0)
    yield "discrete_laplace", (lo,), lo, "unattained"


def cases():
    for family, sample, fixed, expected in exact():
        req = request(family, sample, fixed)
        if isinstance(expected, str):
            yield req, Certificate(req, expected)
        else:
            *values, flag = expected
            yield req, Certificate(req, "ok", *map(word, values), flag=flag)
    for family, samples in (("gumbel", GUMBEL), ("logistic", LOGISTIC),
                            ("loglogistic", LOG_LOGISTIC)):
        for xs in samples:
            yield request(family, xs), None
    for mu, xs in FRECHET:
        yield request("frechet", xs, mu), None


def malformed():
    # Missing or spurious held parameter. Even a plausible outcome for the
    # sample with an implicit zero hold must be rejected.
    yield b"U1 frechet 1 0", b"invalid"
    yield b"U1 normal_sd 1 0", b"unbounded"
    yield b"U1 binomial 1 0", b"multiple"
    yield b"U1 exponential 1 0 0", b"unbounded"


def produce(exe):
    tests = list(cases())
    batch = b"".join(encode_request(req) for req, _ in tests)
    bad = [req + b"\n" for req, _ in malformed()]
    output, elapsed = run([exe], batch + b"".join(bad))
    rows = output.splitlines(keepends=True)
    if rows[-len(bad):] != [b"error\n"] * len(bad):
        raise AssertionError("producer failed held parameter arity checks")
    records = {}
    for (req, expected), row in zip(tests, rows[:-len(bad)], strict=True):
        cert = decode_certificate(row, req)
        if encode_certificate(cert) != row:
            raise AssertionError(("noncanonical output", row))
        if expected is None:
            if cert.status != "ok":
                raise AssertionError((req, cert.status))
        elif cert != expected:
            raise AssertionError((expected, cert))
        records.setdefault(req.family, []).append(cert)
    # Exact excess 1 + 2^-53 changes the shape by one word. Rounding the
    # excess before fitting silently makes the last sample match the first.
    shapes = [c.first for c in records["frechet"]]
    if shapes[2] != shapes[0] or shapes[3] != shapes[0] + 1:
        raise AssertionError(shapes)
    print(f"producer: {len(tests)} records, {len(bad)} malformed, {len(output)} output bytes, {elapsed:.3f}s")
    return records


def attacks(records):
    for family, group in records.items():
        c = group[0]
        for field in ("first", "second"):
            value = getattr(c, field)
            if value is not None:
                for delta in (-1, 1):
                    yield f"{family} {field} {delta:+}", replace(c, **{field: value + delta})
        if c.a is None and c.c is None:
            yield f"{family} domain", replace(c, flag=1-c.flag)
            yield f"{family} false invalid", Certificate(c.request, "invalid")
    for family, status in (("normal_sd", "unbounded"), ("laplace", "overflow"),
                           ("rayleigh", "multiple"), ("discrete_laplace", "unattained")):
        yield f"false {status}", Certificate(records[family][0].request, status)
    zero = Box(0, 0)
    for family in ("gumbel", "frechet"):
        c = records[family][0]
        yield f"{family} swapped probes", replace(c, a=c.b, b=c.a)
        yield f"{family} cut log", replace(c, b=replace(c.b, cut_log=zero))
    c = records["frechet"][0]
    yield "threshold at minimum", replace(c, request=replace(c.request, fixed=word(1.)))
    yield "wrong excess", replace(c, z=(*c.z[:-1], zero))
    for family in ("logistic", "loglogistic"):
        c = records[family][0]
        yield f"{family} spurious symmetry", replace(c, pair=1)
        yield f"{family} zero precision", replace(c, k=zero)
        yield f"{family} wrong face", replace(c, faces=(zero, *c.faces[1:]))
        yield f"{family} constant sample", replace(
            c, request=replace(c.request, words=(c.request.words[0],) * len(c.request.words)))
    # Exact ties belong to the even location on opposite sides of the two cuts.
    for i, c in enumerate(records["logistic"][-2:]):
        left, right = c.request.words
        even, odd = (left, right) if left % 2 == 0 else (right, left)
        if c.first != even or c.pair != 1:
            raise AssertionError(("midpoint", i, c.first, even))
        yield f"logistic midpoint odd {i}", replace(c, first=odd)
    for family in ("logistic", "loglogistic"):
        c = next(c for c in records[family] if c.pair == 1)
        yield f"{family} paired top", replace(c, faces=(*c.faces[:-1], zero))
    yield "loglogistic scale cut", replace(records["loglogistic"][0], lower=zero)


def negatives(records):
    for req, suffix in malformed():
        yield req.decode(), req + b"\n" + req + b" " + suffix + b"\n", b"reject\n"
    for name, c in attacks(records):
        yield name, pair(c), b"reject\n"
    # Keep the correct answer but substitute another request with the same MLE.
    for family in ("normal_mean", "halfnormal_center", "frechet"):
        c = records[family][0]
        fixed = word(-0.) if family == "frechet" else word(3.)
        yield family + " changed hold", (encode_request(replace(c.request, fixed=fixed))
                                         + encode_certificate(c)), b"reject\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    records = produce(parser.parse_args().producer.resolve())
    verify("valid", [(f"{family} {i}", pair(c), b"accept\n")
                     for family, group in records.items() for i, c in enumerate(group)])
    verify("altered", list(negatives(records)))


if __name__ == "__main__":
    main()
