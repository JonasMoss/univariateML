"""Exact fixed-cutoff Huber joint fit and binary64 witness replay (#90)."""
from dataclasses import dataclass
from fractions import Fraction as Q
from itertools import accumulate
import math

from verifier import bits, cell, decode


def sign(x):
    return (x > 0) - (x < 0)


@dataclass(frozen=True)
class Scale:
    """Positive root of s² = linear*s + constant."""

    linear: Q
    constant: Q

    def __post_init__(self):
        if min(self.linear, self.constant) < 0 or not (self.linear or self.constant):
            raise ValueError("expected one positive scale root")

    def compare(self, p, q):
        """Sign of p + q*s, including exact equality."""
        if not q:
            return sign(p)
        z = -p / q
        return sign(q) if z <= 0 else sign(q)*sign(self.constant + z*(self.linear-z))


def nearest(compare):
    """Search ordered magnitude words using the sign of target minus cut."""
    negative = compare(Q(0)) < 0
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


def coefficient(root, p, q, candidate):
    def compare(cut):
        return root.compare(p-cut, q)

    z = nearest(compare) if candidate is None else float(candidate)
    if not math.isfinite(z):
        raise ValueError("expected a finite candidate")
    c = cell(z)
    signs = [compare(c.lower), compare(c.upper)]
    return dict(affine=[str(p), str(q)], candidate=bits(z), signs=signs,
                decision="certified" if c.compare(*signs) else "excluded")


def active(x, e, split=None):
    """Return the exact maximizing set, optionally checking a proposed core."""
    n = len(x)
    sums = list(accumulate(x, initial=Q(0)))
    h = n//2
    if n % 2 == 0:
        s = e*(sums[n] - 2*sums[h])/n
        left, right = x[h-1]+e*s, x[h]-e*s
        if left <= right:
            if split is not None and split != [h, h]:
                raise ValueError("expected the all-tail Huber split")
            # Even at equality prefer this canonical witness over knot splits.
            loc = {"mu": (left, Q(0))} if left == right else {
                "lower": (left, Q(0)), "upper": (right, Q(0))}
            return [h, h], Scale(s, Q(0)), loc

    squares = list(accumulate((v*v for v in x), initial=Q(0)))
    pairs = ((i, j) for i in range(n) for j in range(i+1, n+1))
    for i, j in pairs if split is None else [split]:
        if type(i) is not int or type(j) is not int or not 0 <= i < j <= n:
            raise ValueError("invalid Huber core")
        a = (sums[j]-sums[i])/(j-i)
        b = e*(n-j-i)/(j-i)
        v = squares[j]-squares[i]-(j-i)*a*a
        t = i*a-sums[i] + sums[n]-sums[j]-(n-j)*a
        root = Scale(e*t/n, v/n)
        if i and root.compare(x[i-1]-a, e-b) > 0:
            continue
        if j < n and root.compare(x[j]-a, -e-b) < 0:
            continue
        if root.compare(x[i]-a, e-b) < 0 or root.compare(x[j-1]-a, -e-b) > 0:
            continue
        return [i, j], root, {"mu": (a, b)}
    raise ValueError("no valid Huber core")


def verify(sample, epsilon, *, candidate=None, split=None):
    """Propose or check rounded words for each coordinate of the maximizing set."""
    data, epsilon = list(map(float, sample)), float(epsilon)
    record = dict(family="huber", held={"epsilon": bits(epsilon)}, inputs=list(map(bits, data)),
                  rounding="binary64 nearest-even")
    if not data or not all(map(math.isfinite, data)) or not 0 < epsilon < math.inf:
        return dict(record, outcome="invalid_input")
    if min(data) == max(data):
        return dict(record, outcome="unbounded")

    core, root, targets = active(sorted(map(Q, data)), Q(epsilon), split)
    targets["sigma"] = Q(0), Q(1)
    if candidate is not None and candidate.keys() != targets.keys():
        raise ValueError("wrong Huber coordinates")
    coefficients = {k: coefficient(root, p, q, None if candidate is None else candidate[k])
                    for k, (p, q) in targets.items()}
    valid = all(c["decision"] == "certified" for c in coefficients.values())
    return dict(record, outcome="singleton" if "mu" in targets else "interval",
                core=core, scale_equation=[str(root.linear), str(root.constant)],
                coefficients=coefficients, decision="certified" if valid else "excluded",
                candidate_in_domain=decode(coefficients["sigma"]["candidate"]) > 0)


def replay(record):
    """Recheck only the supplied split and cells, without word or core search."""
    candidate = {k: decode(c["candidate"]) for k, c in record.get("coefficients", {}).items()}
    rebuilt = verify(map(decode, record["inputs"]), decode(record["held"]["epsilon"]),
                     candidate=candidate, split=record.get("core"))
    if rebuilt != record:
        raise ValueError("Huber witness mismatch")
