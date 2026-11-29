#!/usr/bin/env python3
"""Independently check target transitions by cross-multiplying binomial likelihoods."""
from fractions import Fraction
import json
from pathlib import Path
from time import perf_counter

from check import exact_compare, interval, interval_strings, iv_increment, iv_sign


def main():
    start = perf_counter()
    directory = Path(__file__).resolve().parent
    targets = json.loads((directory / "targets.json").read_text())
    verified = []
    for histogram, runs in targets["integer_reversals"]:
        counts = dict(histogram)
        n = sum(counts.values())
        total = sum(k*v for k, v in counts.items())
        mu = interval(Fraction(total, n))
        assert [s for _, s in runs] == [-1, 1, -1]
        endpoint, _, interior = (k for k, _ in runs)
        steps = {k: s for k, s in runs}
        for (k, s), (following, _) in zip(runs, runs[1:]):
            assert k < following
            steps[following-1] = s

        signs = {}
        for k, s in sorted(steps.items()):
            enclosure = iv_increment(counts, n, mu, k)
            assert iv_sign(enclosure) == exact_compare(counts, n, total, k+1, k) == s
            signs[k] = interval_strings(enclosure)

        order = exact_compare(counts, n, total, interior, endpoint)
        verified.append(dict(counts=histogram, local_maxima=[endpoint, interior],
                             interior_minus_endpoint_sign=order, increments=signs))
        if len(verified) % 10 == 0:
            print(f"Independent exact comparisons checked: {len(verified)}", flush=True)

    result = dict(exact_verified=verified, elapsed_seconds=round(perf_counter()-start, 3))
    (directory / "verified-reversals.json").write_text(json.dumps(result, indent=2)+"\n")


if __name__ == "__main__":
    main()
