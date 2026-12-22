"""Replay adversarial proposals and reject their earlier failure modes."""
import argparse
from dataclasses import replace
from pathlib import Path
import subprocess

from campaign import replay
from random_data import samples
from random_gaps import samples as splits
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
    pairs = [request+raw, request+variant]

    # At a shifted midpoint the lower neighbour owns the fitted scale
    # even when the midpoint itself would round to the upper neighbour.
    for row, mode, word, changes in (
        (list(samples())[17], "asympivot", 8703520143847712261, (1, -1)),
        (list(splits(edges=True))[3], "asymtail", 4631749411791062799, (343,)),
    ):
        _, q, _ = row
        request = encode_request(q)
        raw = subprocess.check_output([producer], input=request)
        c = decode_certificate(raw, q)
        if c.mode != mode or c.second != word:
            raise AssertionError((q, c.mode, c.second))
        pairs.append(request+raw)
        for step in changes:
            pairs.append(request+encode_certificate(replace(c, second=word+step)))
    answers, _ = replay(pairs)
    print("Inverse Burr, Pareto IV and F-Pareto verdicts", answers)
    if answers != [True, False, True, False, False, True, False]:
        raise AssertionError("expected exactly the three original proposals to certify")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    check(parser.parse_args().producer.resolve())
