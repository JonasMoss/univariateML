"""Exact binary64 candidate checks for the rounding pilot (#91)."""

import math
import struct
from dataclasses import dataclass
from fractions import Fraction as Q

# The finite/infinite nearest-even transition, halfway to the virtual 2**1024.
OVERFLOW = Q(2**1024 - 2**970)


def bits(value):
    return struct.pack(">d", value).hex()


def decode(word):
    return struct.unpack(">d", bytes.fromhex(word))[0]


@dataclass(frozen=True)
class Cell:
    lower: Q
    upper: Q
    owns_lower: bool
    owns_upper: bool

    def compare(self, lower_sign, upper_sign):
        """Signs of target minus each cut, obtained without rounding."""
        above = lower_sign > 0 or (lower_sign == 0 and self.owns_lower)
        below = upper_sign < 0 or (upper_sign == 0 and self.owns_upper)
        return above and below

    def decide(self, lo, hi):
        """Classify a closed rational enclosure of a finite real target."""
        if lo > hi:
            raise ValueError("reversed enclosure")
        if lo >= OVERFLOW or hi <= -OVERFLOW:
            return "out_of_range"
        if self.compare(lo - self.lower, hi - self.upper):
            return "certified"
        if not self.compare(hi - self.lower, lo - self.upper):
            return "excluded"
        return "inconclusive"


def cell(z):
    if not math.isfinite(z):
        raise ValueError("expected a finite binary64 candidate")
    if z == 0:
        half = Q(1, 2**1075)
        if math.copysign(1, z) < 0:
            return Cell(-half, Q(0), True, False)
        return Cell(Q(0), half, True, True)

    def cut(direction):
        other = math.nextafter(z, direction)
        if math.isinf(other):
            return OVERFLOW if z > 0 else -OVERFLOW
        return (Q(z) + Q(other)) / 2

    even = int(bits(z), 16) % 2 == 0
    return Cell(cut(-math.inf), cut(math.inf), even, even)


def nearest_cut(compare, *, positive=False):
    """Round using the sign of target minus each exact rational cut.

    Set positive for a known positive target whose score may be undefined
    at zero. The final sentinel decodes to signed infinity on overflow.
    """
    negative = not positive and compare(Q(0)) < 0
    lo, hi = 0, 0x7ff0000000000000
    while lo < hi:
        mid = (lo + hi)//2
        cut = cell(decode(f"{mid:016x}")).upper
        c = -compare(-cut) if negative else compare(cut)
        if c > 0 or (c == 0 and mid % 2):
            lo = mid + 1
        else:
            hi = mid
    return decode(f"{lo | (negative << 63):016x}")


def check_exact(z, value, *, sqrt=False, hex_ratio=False):
    """Return a replayable witness for a rational or its nonnegative square root."""
    c = cell(z)
    if sqrt and value < 0:
        raise ValueError("negative radicand")

    def sign(cut):
        if sqrt and cut < 0:
            return 1
        delta = value - (cut**2 if sqrt else cut)
        return (delta > 0) - (delta < 0)

    signs = [sign(c.lower), sign(c.upper)]
    if sign(OVERFLOW) >= 0 or sign(-OVERFLOW) <= 0:
        decision = "out_of_range"
    else:
        decision = "certified" if c.compare(*signs) else "excluded"
    return dict(candidate=bits(z), target="sqrt" if sqrt else "rational",
                value=([hex(value.numerator), hex(value.denominator)] if hex_ratio
                       else str(value)), signs=signs, decision=decision)


def normal(sample, mean, sd):
    """Verify two independently proposed binary64 coefficients of an all-free fit."""
    x = list(map(float, sample))
    record = dict(family="norm", held=[], inputs=list(map(bits, x)),
                  arithmetic="exact rational", rounding="binary64 nearest-even")
    if not x or not all(map(math.isfinite, x)):
        return dict(record, outcome="invalid_input")
    if min(x) == max(x):
        return dict(record, outcome="unbounded")
    values = list(map(Q, x))
    mu = sum(values) / len(x)
    variance = sum((v - mu)**2 for v in values) / len(x)
    return dict(record, outcome="singleton", candidate_in_domain=sd > 0,
                mean=check_exact(mean, mu),
                sd=check_exact(sd, variance, sqrt=True))


def replay(record):
    x = list(map(decode, record["inputs"]))
    candidates = [decode(record[k]["candidate"]) if k in record else 0.
                  for k in ("mean", "sd")]
    if normal(x, *candidates) != record:
        raise ValueError("rounding witness mismatch")


def logistic_center(sample):
    """Exact symmetry center, or None for a nonconstant asymmetric sample."""
    x = sorted(map(float, sample))
    if not x or not all(map(math.isfinite, x)) or x[0] == x[-1]:
        raise ValueError("expected nonconstant finite observations")
    twice = Q(x[0]) + Q(x[-1])
    if all(Q(a) + Q(b) == twice for a, b in zip(x, reversed(x))):
        return twice / 2
    return None
