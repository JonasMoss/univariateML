"""Replay bounded U1 grid settings, including false and downgraded claims."""
import argparse
import math
from dataclasses import replace
from pathlib import Path

from check_bridge import pair, run, verify
from check_extended import request
from wire import decode_certificate, encode_certificate, encode_request


def samples():
    adjacent = (1.48828125, math.nextafter(1.48828125, math.inf))
    yield "fine", request("weibull", adjacent)
    yield "fine", request("gumbel", adjacent)
    yield "fine", request("frechet", adjacent, 0.)
    yield "wide", request("weibull", (1., 32768.))
    yield "wide", request("frechet", (1., 32768.), .125)
    # The two excesses round to the same binary64 word. The exact cut
    # powers need a wider range even after each probe shifts its inputs.
    a = math.nextafter(.080078125, math.inf)
    yield "finewide", request("frechet", (a, math.nextafter(a, math.inf)), -1.125)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    batch = b"".join(encode_request(req) for _, req in samples())
    output, _ = run([parser.parse_args().producer.resolve()], batch)
    cases = []
    for (mode, req), raw in zip(samples(), output.splitlines(keepends=True), strict=True):
        c = decode_certificate(raw, req)
        if c.mode != mode or encode_certificate(c) != raw:
            raise AssertionError((req, mode, c.mode))
        name = f"{req.family} {mode}"
        cases.append((name, pair(c), b"accept\n"))
        for field in ("first", "second"):
            altered = replace(c, **{field: getattr(c, field) ^ 1})
            cases.append((f"{name} altered {field}", pair(altered), b"reject\n"))
        # Removing the mode either changes the grid or takes a logarithm
        # or power outside the checker's supported argument range.
        tag = mode.encode() + b" "
        lower = b"fine " if mode == "finewide" else b""
        cases.append((f"{name} downgrade", encode_request(req) + raw.replace(tag, lower),
                      b"reject\n"))
    verify("scalar grids", cases)


if __name__ == "__main__":
    main()
