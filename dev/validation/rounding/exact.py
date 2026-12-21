"""Exact binary64 certificates for closed-form MLEs. Standard library only."""
import math
import sys
from fractions import Fraction as Q

import exact_counts
import exact_moments
import exact_reciprocals
from verifier import OVERFLOW, bits, check_exact, decode


ENGINES = {
    **dict.fromkeys(("pois", "geom", "binom", "nbinom"), exact_counts),
    **dict.fromkeys(("norm", "hnorm", "rayleigh"), exact_moments),
    **dict.fromkeys(("exp", "invexp", "invgauss"), exact_reciprocals),
}


def nearest(value, sqrt=False):
    """Round a rational or square root without rounding the input to float."""
    if sqrt and value < 0:
        raise ValueError("negative radicand")
    if not value:
        return 0.
    v = abs(value)
    if v >= (OVERFLOW**2 if sqrt else OVERFLOW):
        return -math.inf if value < 0 else math.inf

    # Locate the binade exactly and express the target in units of one ulp.
    e = v.numerator.bit_length()-v.denominator.bit_length()
    if v < Q(2)**e:
        e -= 1
    step = max(-1074, (e//2 if sqrt else e)-52)
    scaled = v / Q(2)**(2*step if sqrt else step)
    k = scaled.numerator // scaled.denominator
    if sqrt:
        k = math.isqrt(k)
    cut = Q(2*k+1, 2)
    if sqrt:
        cut *= cut
    if scaled > cut or (scaled == cut and k % 2):
        k += 1
    z = math.ldexp(float(k), step)
    return -z if value < 0 else z


def _encode(v):
    return hex(v) if isinstance(v, int) else bits(v)


def _decode(s):
    return int(s, 16) if s.startswith(("0x", "-0x")) else decode(s)


def _in_domain(family, name, z):
    if name in ("mu", "lambda") or (name=="mean" and family=="norm"):
        return True
    if name=="prob":
        return (0 <= z <= 1) if family=="binom" else (0 < z <= 1)
    return z > 0


def verify(sample, family, *, held=None, candidate=None):
    """Find the free coefficients or verify a dictionary of proposed doubles."""
    if family not in ENGINES:
        raise ValueError("unsupported exact family")
    engine = ENGINES[family]
    h = dict(held or {})
    x = list(sample)
    if engine is not exact_counts:
        x = list(map(float, x))
        h = {k:float(v) for k,v in h.items()}
    proposed = None if candidate is None else {k:float(v) for k,v in candidate.items()}
    if proposed is not None and not all(map(math.isfinite, proposed.values())):
        raise ValueError("nonfinite proposal")
    r = dict(family=family, inputs=list(map(_encode, x)),
             held={k:_encode(v) for k,v in h.items()},
             proposed=None if proposed is None else {k:bits(v) for k,v in proposed.items()},
             rounding="binary64 nearest-even", arithmetic="exact rational and squared cuts")
    if engine is not exact_counts and not (x and all(map(math.isfinite, x))
                                           and all(map(math.isfinite, h.values()))):
        return dict(r, outcome="invalid_input", detail="empty or nonfinite data or holds")
    outcome, values, detail = engine.targets(family, x, h)
    r.update(outcome=outcome, detail=detail)
    if outcome!="singleton":
        return r
    if proposed is not None and set(proposed)!=set(values):
        raise ValueError("propose exactly the free coefficients")
    checks = {}
    domain = True
    for name,(v,sqrt) in values.items():
        z = nearest(v,sqrt) if proposed is None else proposed[name]
        # The outermost finite cell witnesses overflow without proposing infinity.
        if not math.isfinite(z):
            z = math.copysign(sys.float_info.max,z)
        checks[name] = check_exact(z,v,sqrt=sqrt,hex_ratio=True)
        domain &= _in_domain(family,name,z)
    decisions = {c["decision"] for c in checks.values()}
    decision = ("out_of_range" if "out_of_range" in decisions else
                "excluded" if "excluded" in decisions else "certified")
    return dict(r, coefficients=checks, decision=decision,
                candidate_in_domain=domain and decision!="out_of_range")


def replay(record):
    proposal = record["proposed"]
    actual = verify(map(_decode,record["inputs"]),record["family"],
                    held={k:_decode(v) for k,v in record["held"].items()},
                    candidate=None if proposal is None else
                    {k:decode(v) for k,v in proposal.items()})
    if actual!=record:
        raise ValueError("exact witness mismatch")
