"""Replay tight and wide log-logistic rectangles and mutated claims in Lean.

Use the environment in README.md and pass the path to the U1 producer.
"""
import argparse
import math
import struct
import subprocess
from dataclasses import replace
from pathlib import Path

from campaign import replay
from campaign_faces import failures
from wire import Box, Request, decode_certificate, encode_certificate, encode_request


def word(x):
    return struct.unpack(">Q", struct.pack(">d", x))[0]


def cases():
    # Strictly below the upper midpoint, for each parity of the lower word.
    for a in (1., math.nextafter(1., 2.)):
        yield "fine", (a, math.nextafter(a, 2.))
    yield "fine", (1., 1. + 2.**-32, 1. + 2.**-31)
    yield "wide", (1., 8192.)
    yield "wide", (1., 4096., 16384.)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    tests = list(cases())
    requests = [Request("loglogistic", tuple(map(word, xs))) for _, xs in tests]
    lines = list(map(encode_request, requests))
    result = subprocess.run([parser.parse_args().producer.resolve()], check=True,
                            input=b"".join(lines), stdout=subprocess.PIPE)
    records = result.stdout.splitlines(keepends=True)
    batch = []
    expected = []
    for (mode, xs), req, line, raw in zip(tests, requests, lines, records, strict=True):
        cert = decode_certificate(raw, req)
        if (cert.mode != mode or encode_certificate(cert) != raw
                or cert.pair != (len(xs) == 2) or any(failures(cert))):
            raise AssertionError((xs, "unexpected witness"))
        if mode == "fine" and cert.pair and cert.second != word(xs[0]):
            raise AssertionError((xs, "incorrect adjacent scale"))
        batch.append(line + raw)
        expected.append(True)
        for bad in (replace(cert, first=cert.first + 1),
                    replace(cert, second=cert.second + 1),
                    replace(cert, faces=(*cert.faces[:-1], Box(0, 0)))):
            batch.append(line + encode_certificate(bad))
            expected.append(False)
    answers, _ = replay(batch)
    if answers != expected:
        raise AssertionError((answers, expected))
    print(f"Lean accepted {len(records)} rectangles and rejected {len(batch) - len(records)} mutations")


if __name__ == "__main__":
    main()
