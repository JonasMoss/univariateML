"""Exercise the U1 producer and standalone verifier, including false claims.

With the Lean project built and LEAN_PATH set, run from the repo root
    python3 dev/validation/rounding/certificates/check_bridge.py /tmp/u-produce

Wall times include one process startup per batch, including Lean imports.
"""
import argparse
import subprocess
import sys
from dataclasses import replace
from pathlib import Path
from time import perf_counter

from wire import Box, Certificate, Request, decode_certificate, encode_certificate, encode_request

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
import check_normal_fit
from check_weibull import SAMPLES
from verifier import bits


def samples():
    for name, xs in check_normal_fit.samples(0):
        if xs:  # Empty samples have no U1 representation.
            yield name, "normal", xs, check_normal_fit.expected(xs)[0]
    for i, xs in enumerate(SAMPLES):
        yield f"weibull {i}", "weibull", xs, "ok"
    yield "constant", "weibull", (1., 1.), "defer"
    yield "zero", "weibull", (0., 1.), "defer"


def run(cmd, batch, cwd=None):
    start = perf_counter()
    result = subprocess.run(cmd, input=batch, stdout=subprocess.PIPE, cwd=cwd, check=True)
    return result.stdout, perf_counter() - start


def malformed():
    for bad in (b"", b"U2 normal 1 0", b"U1 norm 1 0", b"U1 normal 0",
                b"U1 normal 65" + 65 * b" 0", b"U1 normal 2 0", b"U1 normal 1 0 0",
                b"U1  normal 1 0", b"U1 normal 1\t0", b"U1 normal 1 0\r",
                b"U1 normal 1 +0", b"U1 normal 1 -0", b"U1 normal 1 00",
                b"U1 normal 1 18446744073709551616", b"U1 normal 1 0\x00",
                b"U1 normal 1 " + b"9" * 65536):
        yield bad + b"\n"


def produce(exe):
    cases = list(samples())
    requests = [Request(family, tuple(int(bits(x), 16) for x in xs))
                for _, family, xs, _ in cases]
    lines = list(map(encode_request, requests))
    # Verify recovery after oversized input and rejection of an unfinished line.
    bad = list(malformed())
    batch = b"".join(bad + lines + [lines[0][:-1]])
    output, elapsed = run([exe], batch)
    diagnostic = subprocess.run([exe, "--diagnostics"], input=batch, capture_output=True, check=True)
    deferrals = {"constant": b"unbounded", "zero": b"invalid"}
    reasons = [b"error"] * len(bad)
    reasons.extend(deferrals[name] if status == "defer" else b"proposal"
                   for name, _, _, status in cases)
    reasons.append(b"error")
    if diagnostic.stdout != output or diagnostic.stderr.splitlines() != reasons:
        raise AssertionError("producer diagnostic mismatch")
    rows = output.splitlines(keepends=True)
    if rows[:len(bad)] != [b"error\n"] * len(bad) or rows[-1:] != [b"error\n"]:
        raise AssertionError("producer failed malformed request checks")
    records = {}
    for (name, family, _, expected), req, raw in zip(
            cases, requests, rows[len(bad):-1], strict=True):
        cert = decode_certificate(raw, req)
        if encode_certificate(cert) != raw:
            raise AssertionError((name, "noncanonical output"))
        if family == "normal" and cert.status == "ok":
            actual = f"{cert.first} {cert.second} {cert.flag}"
        else:
            actual = cert.status
        if actual != expected:
            raise AssertionError((name, expected, actual))
        records[name] = cert
    print(f"producer: {len(records)} records, {len(bad) + 1} malformed requests, "
          f"{len(output)} output bytes, {elapsed:.3f}s")
    return records


def attacks(n, w):
    # Pass altered numerical claims through the codec to ensure these are
    # genuine semantic tests, independent of malformed input handling.
    for c in (n, w):
        for field in ("first", "second"):
            for delta in (-1, 1):
                wrong = replace(c, **{field: getattr(c, field) + delta})
                yield f"{c.request.family} {field} {delta:+}", wrong
    yield "incorrect domain", replace(n, flag=1 - n.flag)
    for status in ("invalid", "unbounded", "overflow"):
        yield f"false {status}", Certificate(n.request, status)
    yield "wrong sample", replace(w, request=replace(w.request, words=w.request.words[::-1]))
    zero = Box(0, 0)
    yield "wrong log", replace(w, z=(*w.z[:-1], zero))
    yield "wrong weight", replace(w, a=replace(w.a, weights=(zero, *w.a.weights[1:])))
    yield "wrong cut log", replace(w, b=replace(w.b, cut_log=zero))
    yield "wrong cut power", replace(w, a=replace(w.a, cut_power=zero))
    yield "swapped probes", replace(w, a=w.b, b=w.a)


def pair(cert):
    return encode_request(cert.request) + encode_certificate(cert)


def negative_cases(records):
    n = records["sd midpoint lower even"]
    w = records["weibull 0"]
    for name, cert in attacks(n, w):
        raw = encode_certificate(cert)
        decode_certificate(raw, cert.request)
        yield name, pair(cert)
    for name, c in records.items():
        if c.status == "defer":
            yield name, pair(c)
    # Binding must catch even a permutation with exactly the same MLE.
    permuted = replace(n.request, words=n.request.words[::-1])
    yield "substituted request", encode_request(permuted) + encode_certificate(n)
    yield "substituted family", encode_request(replace(w.request, family="normal")) + encode_certificate(w)
    for i, req in enumerate(malformed()):
        yield f"bad request {i}", req + req[:-1] + b" unbounded\n"
    req = encode_request(w.request)
    raw = encode_certificate(w)
    for name, bad in (("error", b"error\n"), ("blank", b"\n"), ("extra", raw[:-1] + b" 0\n"),
                      ("truncated", raw.rsplit(b" ", 1)[0] + b"\n"),
                      ("spaces", raw.replace(b" ok ", b"  ok ")),
                      ("leading zero", raw.replace(b" ok ", b" ok 0")),
                      ("oversized", raw[:-1] + b"0" * 65536 + b"\n")):
        yield name, req + bad


def altered_cases(records):
    for name, data in negative_cases(records):
        yield name, data, b"reject\n"
    n = records["sd midpoint lower even"]
    # A fresh valid pair must still pass after bad records. EOF must not
    # implicitly complete an otherwise correct certificate.
    yield "recovery", pair(n), b"accept\n"
    yield "missing final LF", pair(n)[:-1], b"reject\n"


def verify(label, cases):
    batch = b"".join(data for _, data, _ in cases)
    output, elapsed = run(["lean", "--run", "../validation/rounding/certificates/Verify.lean"],
                          batch, cwd=HERE.parents[2] / "lean")
    for (name, _, expected), answer in zip(cases, output.splitlines(keepends=True), strict=True):
        if answer != expected:
            raise AssertionError((name, expected, answer))
    print(f"{label}: {len(cases)} pairs, {len(batch)} input bytes, {elapsed:.3f}s")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    records = produce(parser.parse_args().producer.resolve())
    verify("valid", [(name, pair(c), b"accept\n") for name, c in records.items()
                     if c.status != "defer"])
    verify("altered + recovery", list(altered_cases(records)))


if __name__ == "__main__":
    main()
