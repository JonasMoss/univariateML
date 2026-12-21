"""Binary64 log-logistic MLE witnesses for both free coefficients."""
import math
from fractions import Fraction
from sys import float_info

from flint import arb, ctx

from logistic import joint, profile
from profiles import PRECISIONS, witness
from verifier import bits, check_exact, decode


def reflection(x):
    """Squared scale under multiplicative symmetry, on sorted positive dyadics."""
    product = Fraction(x[0])*Fraction(x[-1])
    for i in range(1, (len(x)+1)//2):
        if Fraction(x[i])*Fraction(x[-1-i]) != product:
            return None
    return product


def geometric_scale(x, product, proposed):
    if proposed is not None:
        return check_exact(proposed, product, sqrt=True)
    # A rounded Arb midpoint can land on a cell cut for adjacent inputs.
    guess = min(float((arb(x[0])*arb(x[-1])).sqrt().mid()), float_info.max)
    for z in (guess, math.nextafter(guess, 0.), math.nextafter(guess, math.inf)):
        if math.isfinite(z):
            result = check_exact(z, product, sqrt=True)
            if result["decision"] == "certified":
                return result
    return dict(decision="inconclusive")


def log_ratio(v, base):
    # Form an exact small gap before division. Avoid log1p near -1.
    if v < base:
        return -log_ratio(base, v)
    return ((arb(v)-arb(base))/arb(base)).log1p()


def enclosures(x, method, record, *, max_radius=None):
    """Yield public shape and scale balls. x is sorted, positive and nonconstant."""
    if method == "joint":
        origin = x[len(x)//2]
        width = log_ratio(x[-1], x[0])
        y = [log_ratio(v, origin)/width for v in x]
        for m,s in joint(y, record):
            if s > 0:
                yield 1/(width*s), arb(origin)*(width*m).exp()
    else:
        # Independently transform the data, normalize from the lower median,
        # and reconstruct through the absolute log location.
        logs = [arb(v).log() for v in x]
        width = logs[-1]-logs[0]
        if not width > 0:
            return
        anchor = logs[(len(x)-1)//2]
        y = [(v-anchor)/width for v in logs]
        for m,s in profile(y, record, max_radius=max_radius):
            yield 1/(s*width), (anchor+width*m).exp()


def verify(sample, *, candidate=None, method="joint", precisions=PRECISIONS):
    if method not in ("joint", "profile"):
        raise ValueError("expected joint or profile")
    x = list(map(float, sample))
    proposed = None if candidate is None else tuple(map(float, candidate))
    if proposed is not None and (len(proposed)!=2 or not all(map(math.isfinite, proposed))):
        raise ValueError("expected finite shape and scale")
    record = dict(family="llogis", held=[], inputs=list(map(bits, x)), method=method,
                  proposed=None if proposed is None else list(map(bits, proposed)),
                  precisions=list(precisions), passes=0)
    if not x or not all(math.isfinite(v) and v > 0 for v in x):
        return dict(record, outcome="invalid_input")
    x.sort()
    if x[0] == x[-1]:
        return dict(record, outcome="unbounded")
    product = reflection(x)
    record.update(outcome="singleton", decision="inconclusive", symmetric=product is not None)
    a,b = proposed or (None,None)
    for precision in record["precisions"]:
        if not isinstance(precision,int) or precision < 64:
            raise ValueError("use at least 64 bits")
        with ctx.workprec(precision):
            for shape,scale in enclosures(x, method, record):
                first = witness(shape,a)
                second = (witness(scale,b) if product is None
                          else geometric_scale(x,product,b))
                record.update(precision=precision, coefficients=dict(shape=first,scale=second))
                decisions = first["decision"],second["decision"]
                if "inconclusive" in decisions:
                    continue
                if "out_of_range" in decisions:
                    return dict(record, decision="out_of_range")
                if "excluded" in decisions:
                    return dict(record, decision="excluded")
                return dict(record, decision="certified",
                            candidate_in_domain=all(decode(c["candidate"]) > 0
                                                    for c in (first,second)))
    return dict(record, reason="precision or refinement budget exhausted")


def replay(record):
    proposal = record["proposed"]
    actual = verify(map(decode,record["inputs"]), method=record["method"],
                    candidate=None if proposal is None else list(map(decode,proposal)),
                    precisions=record["precisions"])
    if actual != record:
        raise ValueError("log-logistic witness mismatch")
