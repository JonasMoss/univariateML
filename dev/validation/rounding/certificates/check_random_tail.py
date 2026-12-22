"""Isolate the inverse Burr replay failure at seed 5903, zero-based row 21."""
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
    pad = 10**9  # grid unit 10^-40
    wider = tuple((e, Box(w.lo-pad, w.hi+pad)) for e, w in c.shifted)
    variant = encode_certificate(replace(c, shifted=wider))
    answers, _ = replay([request+raw, request+variant])
    print("Original and widened verdicts", answers)
    if not answers[1]:
        raise AssertionError("wider exponential boxes did not certify the original words")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    check(parser.parse_args().producer.resolve())
