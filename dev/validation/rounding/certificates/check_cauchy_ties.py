"""Check Cauchy location ties and nearby asymmetric controls across binades."""
import argparse
from dataclasses import replace
from pathlib import Path

from check_bridge import pair, run, verify
from wire import Request, decode_certificate, encode_request


def main(exe):
    bases = (1, 2**52-2, 2**52, 24 << 52, 1000 << 52, 2023 << 52,
             2046 << 52, (2047 << 52)-8)
    tie = (0, 1, 2, 3)
    patterns = ((0, 1, 2), (0, 1, 3), tie, (0, 1, 2, 4), (0, 1, 2, 3, 4),
                (0, 1, 2, 3, 6), (0, 1, 1, 2, 3), (0, 1, 2, 2, 3))
    samples = [(base, pattern, Request("cauchy", tuple(base+j for j in pattern)))
               for base in bases for pattern in patterns]
    batch = b"".join(encode_request(q) for _, _, q in samples)
    out, _ = run([exe], batch)
    rows = []
    for (base, pattern, q), raw in zip(samples, out.splitlines(keepends=True), strict=True):
        c = decode_certificate(raw, q)
        if c.status != "ok":
            raise AssertionError((q, c.status))
        rows.append((q, pair(c), b"accept\n"))
        if pattern == tie:
            # The four levels are equally spaced, even across min normal.
            even = base + 1 + ((base + 1) % 2)
            if c.first != even:
                raise AssertionError((q, even, c.first))
            odd = base + 1 + (base % 2)
            rows.append((q, pair(replace(c, first=odd)), b"reject\n"))
    verify("Cauchy reflection", rows)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    main(parser.parse_args().producer.resolve())
