"""Check adaptive exponential boxes on inverse Burr, seed 5903, row 21."""
import argparse
from dataclasses import replace
from pathlib import Path
import subprocess

from campaign import replay
from random_data import samples
from wire import Box, decode_certificate, encode_certificate, encode_request


def check(producer):
    _, q, _ = list(samples())[21]
    request = encode_request(q)
    raw = subprocess.check_output([producer], input=request)
    c = decode_certificate(raw, q)
    if c.mode != "asymtail" or len(c.shifted) != 24 or any(abs(e) == 4097 for e, _ in c.shifted):
        raise ValueError("expected 24 ordinary exponential boxes")
    # Restore the old radius 10^-34 on the 10^-40 grid, allowing
    # for outward rounding. Keep both proposed words and all shifts.
    pad = 10**6
    narrow = []
    for e, w in c.shifted:
        mid = (w.lo+w.hi)//2
        narrow.append((e, Box(mid-pad, mid+pad+1)))
    variant = encode_certificate(replace(c, shifted=tuple(narrow)))
    answers, _ = replay([request+raw, request+variant])
    print("Adaptive and fixed-radius verdicts", answers)
    if answers != [True, False]:
        raise AssertionError("expected only the adaptive exponential boxes to certify")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    check(parser.parse_args().producer.resolve())
