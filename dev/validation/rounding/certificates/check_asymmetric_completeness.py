"""Challenge exact scale ties and distinguish two fixed-precision failures."""
import argparse
from collections import Counter
from dataclasses import replace
from fractions import Fraction
import math
from pathlib import Path
import subprocess

from mpmath import mp

from campaign import replay
from check_bridge import pair
from check_six import request, word
from wire import decode_certificate, encode_certificate, encode_request


def reflected_product(data, threshold):
    """Return the exact squared geometric center, or None for broken symmetry."""
    xs = sorted(Fraction(x)-Fraction(threshold) for x in data)
    if not xs or xs[0] <= 0 or xs[0] == xs[-1]:
        raise ValueError("expected distinct levels and positive excesses")
    product = xs[0]*xs[-1]
    return product if all(x*y == product for x, y in zip(xs, reversed(xs))) else None


def ties():
    # The two excesses are M/2 and 2M. M is exactly an odd half-step
    # above 1, hence k is independent of j and of the common rescaling.
    for exponent in (-500, 0, 500):
        unit = math.ldexp(1., exponent)
        for j in (1, 3):
            data = ((-.5+j*2.**-54)*unit, (1+j*2.**-52)*unit)
            m = (1+Fraction(j, 2**53))*Fraction(unit)
            if reflected_product(data, -unit) != m*m:
                raise AssertionError(data)
            lo = word(unit)+(j-1)//2
            even, odd = (lo, lo+1) if lo % 2 == 0 else (lo+1, lo)
            for q in (request("pareto4", data, 1., -unit),
                      request("fpareto", data[::-1], 1., 1., -unit)):
                yield q, even, odd


def close_power(e, digits):
    # h*tanh(h/2) = 1, where h is power times half the log range.
    # The input gap survives log1p even when adding it to 1 would lose it.
    with mp.workdps(digits):
        h = mp.findroot(lambda t: t*mp.tanh(t/2)-1, (1, 2))
        return word(float(2*h/mp.log1p(mp.ldexp(1, -e))))


def check(exe, producer_only):
    rows = list(ties())
    # These are probes of current budgets. An improved producer may
    # recover either case, but must then pass replay and numerical checks.
    probes = [request("pareto4", (0., 2.**-e), 1., -1.) for e in (200, 500)]
    requests = [q for q, _, _ in rows]+probes
    batch = b"".join(map(encode_request, requests))
    p = subprocess.run([exe, "--audit-asymmetric"], input=batch, capture_output=True, check=True)
    records, labels, stages = [], [], Counter()
    for i, (q, line, diagnostic) in enumerate(zip(requests, p.stdout.splitlines(keepends=True),
                                                 p.stderr.decode().splitlines(), strict=True)):
        c = decode_certificate(line, q)
        if encode_certificate(c) != line:
            raise ValueError("noncanonical output")
        stage = diagnostic.split()[0]
        stages[stage] += 1
        records.append(pair(c))
        labels.append(c.status != "defer")
        if i < len(rows):
            _, even, odd = rows[i]
            if (stage, c.mode, c.first, c.second) != ("proposal", "asymtie", 0x4001d03447ea04d2, even):
                raise AssertionError((q, stage, c.mode, c.first, c.second))
            for bad in (replace(c, second=odd), replace(c, first=c.first+1),
                        replace(c, request=replace(q, fixed=word(2.)))):
                records.append(pair(bad))
                labels.append(False)
        else:
            e = (200, 500)[i-len(rows)]
            expected = (close_power(e, 100), word(1.))
            print("shifted gap", e, c.status, diagnostic, "control", expected)
            if expected[0] != close_power(e, 180):
                raise ArithmeticError("unstable power control")
            if c.status != "defer" and (c.status, c.first, c.second) != ("ok", *expected):
                raise AssertionError(q)
            if stage in ("range", "witness") and tuple(map(int, diagnostic.split()[1:])) != expected:
                raise AssertionError(("candidate disagreement", q))
    print("Producer stages", stages, flush=True)
    if not producer_only:
        answers, _ = replay(records)
        for j, (result, expected) in enumerate(zip(answers, labels, strict=True)):
            if result != expected:
                raise AssertionError((j, result, records[j].splitlines()[0]))
        print("Lean accepted", sum(answers), "ties and rejected", len(records)-sum(answers),
              "alterations or deferrals")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    check(args.producer.resolve(), args.producer_only)
