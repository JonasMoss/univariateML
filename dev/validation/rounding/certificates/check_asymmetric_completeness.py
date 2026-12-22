"""Require certificates for exact scale ties and tiny shifted gaps."""
import argparse
from collections import Counter
from dataclasses import replace
from fractions import Fraction
import math
from pathlib import Path
from random import Random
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


def midpoint(unit, j):
    # The two excesses are M/2 and 2M. M is exactly an odd half-step
    # above unit, hence k is independent of j and of the common rescaling.
    data = ((-.5+j*2.**-54)*unit, (1+j*2.**-52)*unit)
    lo = word(unit)+(j-1)//2
    even, odd = (lo, lo+1) if lo % 2 == 0 else (lo+1, lo)
    return data, even, odd


def ties():
    for exponent in (-500, 0, 500):
        unit = math.ldexp(1., exponent)
        for j in (1, 3):
            data, even, odd = midpoint(unit, j)
            m = (1+Fraction(j, 2**53))*Fraction(unit)
            if reflected_product(data, -unit) != m*m:
                raise AssertionError(data)
            for q in (request("pareto4", data, 1., -unit),
                      request("fpareto", data[::-1], 1., 1., -unit)):
                yield q, even, odd


def power_control(digits, *, e=None, m=1, center=0, ratios=None):
    with mp.workdps(digits):
        if ratios:
            radii = [mp.log(mp.mpf(r.numerator)/r.denominator) for r in ratios]

            def spread(k):
                return sum(k*z*mp.tanh(k*z/2) for z in radii)-len(radii)-mp.mpf(center)/2

            return word(float(mp.findroot(spread, (2, 5))))
        # With one radius, h is power times half the log range. Each
        # off-center observation contributes h*tanh(h/2).
        h = mp.findroot(lambda t: 2*m*t*mp.tanh(t/2)-(2*m+center), (1, 2))
        # log1p retains the gap even when adding it to 1 would lose it.
        gap = mp.log(4) if e is None else mp.log1p(mp.ldexp(1, -e))
        return word(float(2*h/gap))


def stable_power(**kwargs):
    power = power_control(100, **kwargs)
    if power != power_control(180, **kwargs):
        raise ArithmeticError("unstable power control")
    return power


def fixtures():
    power = stable_power()
    if power != 0x4001d03447ea04d2:
        raise ArithmeticError("pair power disagrees with reference")
    for q, even, odd in ties():
        yield q, "asymtie", power, even, odd

    for e in (200, 500, 1000, 1022):
        data = (0., 2.**-e)
        power = stable_power(e=e)
        # sqrt(1+2^-e) lies strictly between 1 and its upper cut.
        for q in (request("pareto4", data, 1., -1.),
                  request("fpareto", data[::-1], 1., 1., -1.)):
            yield q, "asymscaled", power, word(1.), word(1.)+1

    rng = Random(90)
    for m, j in ((2, 1), (3, 3)):
        endpoints, even, odd = midpoint(1., j)
        for center in (0, 1):
            data = list(endpoints)*m + [j*2.**-53]*center
            rng.shuffle(data)
            if reflected_product(data, -1.) != (1+Fraction(j, 2**53))**2:
                raise AssertionError(data)
            q = (request("pareto4", data, 1., -1.) if m == 2 else
                 request("fpareto", data, 1., 1., -1.))
            yield q, "asymreflect", stable_power(m=m, center=center), even, odd

    # 2^53+73 is divisible by 3, 5 and 7. Both ratios and their
    # reciprocals therefore give binary64 observations after shifting.
    ratios = (Fraction(5, 3), Fraction(7, 5), Fraction(5, 3))
    mid = 1+Fraction(73, 2**53)
    data = [float(mid*t-1) for r in ratios for t in (r, 1/r)] + [float(mid-1)]
    rng.shuffle(data)
    if reflected_product(data, -1.) != mid**2 or len(set(data)) != 5:
        raise AssertionError(data)
    _, even, odd = midpoint(1., 73)
    power = stable_power(ratios=ratios, center=1)
    yield request("pareto4", data, 1., -1.), "asymreflect", power, even, odd


def alterations(c, wrong_scale):
    yield replace(c, second=wrong_scale)
    yield replace(c, first=c.first+1)
    yield replace(c, request=replace(c.request, fixed=word(2.)))
    if c.mode == "asymreflect":
        # Identity is an involution but fails the exact product test.
        yield replace(c, mirror=tuple(range(len(c.mirror))))
        # Reuse a partner of another copy. All products still agree,
        # but the map no longer respects multiplicities.
        i, j = next((i, j) for i, x in enumerate(c.request.words)
                    for j, y in enumerate(c.request.words) if i < j and x == y)
        yield replace(c, mirror=c.mirror[:i]+(c.mirror[j],)+c.mirror[i+1:])


def check(exe, producer_only):
    rows = list(fixtures())
    batch = b"".join(encode_request(q) for q, *_ in rows)
    p = subprocess.run([exe, "--audit-asymmetric"], input=batch, capture_output=True, check=True)
    records, labels, modes = [], [], Counter()
    for row, line, diagnostic in zip(rows, p.stdout.splitlines(keepends=True),
                                     p.stderr.decode().splitlines(), strict=True):
        q, mode, power, scale, wrong_scale = row
        c = decode_certificate(line, q)
        if encode_certificate(c) != line:
            raise ValueError("noncanonical output")
        if diagnostic.split()[0] != "proposal" or (c.status, c.mode, c.first, c.second) != (
                "ok", mode, power, scale):
            raise AssertionError((row, diagnostic, c.status, c.mode, c.first, c.second))
        modes[mode] += 1
        records.append(pair(c))
        labels.append(True)
        for bad in alterations(c, wrong_scale):
            records.append(pair(bad))
            labels.append(False)
    print("Producer modes", modes, flush=True)
    if not producer_only:
        answers, _ = replay(records)
        for j, (result, expected) in enumerate(zip(answers, labels, strict=True)):
            if result != expected:
                raise AssertionError((j, result, records[j].splitlines()[0]))
        print("Lean accepted", sum(answers), "certificates and rejected", len(records)-sum(answers),
              "alterations")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    check(args.producer.resolve(), args.producer_only)
