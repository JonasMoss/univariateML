"""Check extreme joint fits against Arb, then replay genuine and altered U1 records."""
import argparse
import math
import struct
from collections import Counter
from dataclasses import replace
from pathlib import Path

from campaign_arb import value
from campaign_joint import FAMILIES
from check_improvements import arb_control, inputs, produce, verify
from wire import Box, Request, encode_certificate, encode_request


def extra():
    for family in FAMILIES:
        for e in (-800, 800):
            xs = [math.ldexp(x, e) for x in (1., 2., 4.)]
            words = tuple(struct.unpack(">Q", struct.pack(">d", v))[0] for v in xs)
            yield e, Request(family, words, 0 if family == "frechet" else None)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=2)
    args = parser.parse_args()
    stress = [(seed, r) for seed, r in inputs("stress") if max(map(value, r.words)) > 2.**200]
    if Counter(r.family for _, r in stress) != {f: 16 for f in FAMILIES}:
        raise AssertionError("extreme sample set changed")
    samples = stress + list(extra())
    records = produce(args.producer, samples)
    arb_control(samples, records, "stress")
    good, bad = [], []
    seen = set()
    for c, pair in records:
        family = c.request.family
        scaled = family in ("gumbel", "logistic")
        if not pair or c.mode != ("scaled" if scaled else "wide"):
            raise AssertionError(("missing range witness", c))
        good.append(pair)
        if family in seen:
            continue
        seen.add(family)
        line = encode_request(c.request)
        for changed in (replace(c, first=c.first ^ 1), replace(c, second=c.second ^ 1)):
            bad.append(line + encode_certificate(changed))
        if scaled:
            # Same integers interpreted in the original units.
            bad.append(line + encode_certificate(replace(c, mode=None)))
        else:
            # Keep a well-formed but false log interval for the smallest input.
            i = min(range(len(c.z)), key=lambda j: value(c.request.words[j]))
            z = list(c.z)
            z[i] = Box(z[i].lo + 10**26, z[i].hi + 10**26)
            bad.append(line + encode_certificate(replace(c, z=tuple(z))))
    verdicts = verify(good + bad, args.jobs)
    for expected, group in ((True, good), (False, bad)):
        for pair in group:
            if verdicts[pair] != expected:
                raise AssertionError(("unexpected verdict", expected, pair))
    print(len(stress), "stress and", len(good)-len(stress), "extra accepted,",
          len(bad), "altered records rejected")


if __name__ == "__main__":
    main()
