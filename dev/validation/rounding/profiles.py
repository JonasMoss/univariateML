"""Research certificates for two free coefficients. Requires python-flint 0.9.0."""
import math
from fractions import Fraction

from flint import arb, ctx

from verifier import OVERFLOW, bits, cell, decode


NAMES = {"gumbel": ("mu", "sigma"), "weibull": ("shape", "scale"),
         "frechet": ("lambda", "sigma"), "invweibull": ("shape", "scale")}
PRECISIONS = (96, 192, 384, 768, 1536, 3072)


def transform(x, family, mu):
    # Use nonnegative log1p arguments even at extreme dynamic range.
    low, high = arb(min(x)), arb(max(x))
    if family == "gumbel":
        anchor, width = low, high - low
        distance = [arb(v) - low for v in x]
    elif family == "weibull":
        anchor = high
        width = ((high - low) / low).log1p()
        distance = [((high - v) / arb(v)).log1p() for v in x]
    else:
        anchor = low - arb(mu)
        width = ((high - low) / anchor).log1p()
        distance = [((arb(v) - low) / anchor).log1p() for v in x]
    return anchor, width, [v / width for v in distance]


def propose(d):
    """Untrusted binary64 Newton iterations safeguarded by bisection."""
    x = list(map(float, d))
    n = len(x)
    mean = math.fsum(x) / n
    lo, hi = 0., 1.
    s = mean
    best, smallest = s, math.inf
    for _ in range(24):
        if not lo < s < hi:
            s = (lo + hi) / 2
        total = first = second = 0.
        for v in x:
            w = math.exp(-v / s)
            total += w
            first += w*v
            second += w*v*v
        e = first / total
        f = s - mean + e
        if abs(f) < smallest:
            best, smallest = s, abs(f)
        if abs(f) <= 2e-15*s:
            break
        if f > 0:
            hi = s
        else:
            lo = s
        slope = 1 + (second / total - e*e)/(s*s)
        step = f/slope if slope > 0 else math.inf
        # A Newton step nearly spanning the bracket can bounce between ends.
        s = s - step if abs(step) < .875*(hi-lo) else (lo + hi)/2
    return best if 0 < best <= 1 else 0.5


def enclosure(d, mean, s):
    """Enclose the root and its normalized log mean, or give a new probe."""
    total = first = second = arb(0)
    for v in d:
        w = (-v / s).exp()
        total += w
        first += w*v
        second += w*v*v
    e = first / total
    variance = second / total - e*e
    f = s - mean + e
    slope = 1 + variance / (s*s)
    if not slope > 0:
        return None, None
    step = -f / slope
    probe = (s + step).mid()
    radius = f.abs_upper()
    lower = s - radius
    if not lower > 0:
        return None, probe
    # The exact slope is at least one. Bound both Taylor remainders
    # over the entire residual interval, including the true solution.
    l3 = lower*lower*lower
    error = radius*radius / (8*l3)
    delta = step + arb(0, error*(2 + 1/lower))
    root = s + delta
    if not root > 0:
        return None, probe
    log_mean = (total / len(d)).log()
    location = s*log_mean + (log_mean + e/s)*delta + arb(0, error)
    # True location is in [-1,0]. Avoid exponentiating a useless wide ball.
    if not -2 < location < 1:
        return None, probe
    return (root, location), probe


def public(pair, family, anchor, width):
    s, location = pair
    if family == "gumbel":
        return anchor - width*location, width*s
    exponent = width*location
    if family != "weibull":
        exponent = -exponent
    return 1/(width*s), anchor*exponent.exp()


def rational(endpoint):
    m, e = map(int, endpoint.man_exp())
    return Fraction(m) * Fraction(2)**e


def witness(ball, candidate):
    if not ball.is_finite():
        return {"decision": "inconclusive"}
    lo, hi = rational(ball.lower()), rational(ball.upper())
    record = {"bounds": [str(lo), str(hi)]}
    if lo >= OVERFLOW or hi <= -OVERFLOW:
        return dict(record, decision="out_of_range")
    if candidate is None:
        if lo <= -OVERFLOW or hi >= OVERFLOW:
            return dict(record, decision="inconclusive")
        candidate = float(lo)
    return dict(record, candidate=bits(candidate), decision=cell(candidate).decide(lo, hi))


def verify(sample, family, *, mu=0., candidate=None, precisions=PRECISIONS):
    """Verify a proposed pair, or find a certified pair when candidate is omitted."""
    if family not in NAMES:
        raise ValueError("unknown family")
    names = NAMES[family]
    x = list(map(float, sample))
    mu = float(mu)
    if not math.isfinite(mu) or (family != "frechet" and mu != 0):
        raise ValueError("only Frechet accepts a finite threshold")
    proposals = (None, None) if candidate is None else tuple(map(float, candidate))
    if candidate is not None and (len(proposals) != 2 or not all(map(math.isfinite, proposals))):
        raise ValueError("expected two finite candidates")
    record = dict(family=family, held={"mu": bits(mu)} if family == "frechet" else {},
                  inputs=list(map(bits, x)), precisions=list(precisions), passes=0,
                  proposed=None if candidate is None else list(map(bits, proposals)))
    if not x or not all(map(math.isfinite, x)) or (family != "gumbel" and min(x) <= mu):
        return dict(record, outcome="invalid_input")
    if min(x) == max(x):
        return dict(record, outcome="unbounded")
    record.update(outcome="singleton", decision="inconclusive")
    for precision in record["precisions"]:
        if not isinstance(precision, int) or precision < 64:
            raise ValueError("use at least 64 bits")
        with ctx.workprec(precision):
            anchor, width, d = transform(x, family, mu)
            mean = sum(d) / len(d)
            s = arb(propose(d))
            for _ in range(5):
                record["passes"] += 1
                pair, probe = enclosure(d, mean, s)
                if pair is not None:
                    balls = public(pair, family, anchor, width)
                    checks = [witness(b, z) for b, z in zip(balls, proposals)]
                    record.update(precision=precision, coefficients=dict(zip(names, checks)))
                    decisions = [c["decision"] for c in checks]
                    if "inconclusive" not in decisions:
                        if "out_of_range" in decisions:
                            return dict(record, decision="out_of_range")
                        if "excluded" in decisions:
                            return dict(record, decision="excluded")
                        values = [decode(c["candidate"]) for c in checks]
                        valid = values[1] > 0 and (family == "gumbel" or values[0] > 0)
                        return dict(record, decision="certified", candidate_in_domain=valid)
                if probe is None or not 0 < probe <= 1 or probe == s:
                    break
                s = probe
    return dict(record, reason="precision or refinement budget exhausted")


def replay_profile(record):
    proposal = record["proposed"]
    check = verify(map(decode, record["inputs"]), record["family"],
                   mu=decode(record["held"].get("mu", bits(0.))),
                   candidate=None if proposal is None else list(map(decode, proposal)),
                   precisions=record["precisions"])
    if check != record:
        raise ValueError("profile witness mismatch")
