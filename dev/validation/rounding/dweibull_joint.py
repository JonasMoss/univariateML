"""Joint type I discrete Weibull certificates using python-flint (#90)."""
from collections import Counter
import math

from flint import arb, ctx

from held import dyadic
from verifier import bits, cell, decode

PRECISIONS = (128, 256, 512, 1024)


def _chart(counts):
    # alpha = u - beta*center. Fix a dyadic center throughout a solve.
    mid = [(arb(2*k+1)/2).log() for k in counts]
    n = sum(counts.values())
    center = (sum(z*w for z, w in zip(mid, counts.values()))/n).mid()
    sd = (sum((z-center)**2*w for z, w in zip(mid, counts.values()))/n).sqrt()
    data = [(w, arb(k).log()-center if k else None, arb(k+1).log()-center)
            for k, w in counts.items()]
    return center, data, sd


def _derivatives(data, u, beta):
    """Gradient and negative Hessian of sum(-A + log(1 - exp(-D)))."""
    g = h = p = q = r = arb(0)
    for w, x, y in data:
        B = (u+beta*y).exp()
        if x is None:
            A = Ax = Axx = arb(0)
        else:
            A = (u+beta*x).exp()
            Ax, Axx = A*x, A*x*x
        D = B-A
        if not D > 0:
            return None
        E = B*y-Ax
        F = B*y*y-Axx
        gap = -(-D).expm1()
        t = (-D).exp()/gap
        v = t/gap
        g += w*(-A+t*D)
        h += w*(-Ax+t*E)
        p += w*(A-t*D+v*D*D)
        q += w*(Ax-t*E+v*D*E)
        r += w*(Axx-t*F+v*E*E)
    return g, h, p, q, r


def _step(data, u, b):
    """Test a Newton image in relative shape coordinates (u+s, b*(1+t))."""
    z = _derivatives(data, u, b)
    if z is None:
        return None, None
    g, h, p, q, r = z
    h, q, r = b*h, b*q, b*b*r
    det = p*r-q*q
    if not det > 0:
        return None, None
    c, d, e = (r/det).mid(), (-q/det).mid(), (p/det).mid()
    if not c*e-d*d > 0:
        return None, None
    du, db = c*g+d*h, d*g+e*h
    norm = max(du.abs_upper(), db.abs_upper())
    damp = max(arb(1), 2*norm)
    probe = (u+du.mid()/damp).mid(), (b*(1+db.mid()/damp)).mid()
    if not norm < arb((1, -32)):
        return None, probe
    radius = (2*norm+arb((1, -ctx.prec))).upper()
    unit = arb(0, radius)
    z = _derivatives(data, u+unit, b*(1+unit))
    if z is None:
        return None, probe
    _, _, p, q, r = z
    q, r = b*q, b*b*r
    s = du+(1-c*p-d*q)*unit-(c*q+d*r)*unit
    t = db-(d*p+e*q)*unit+(1-d*q-e*r)*unit
    if s.abs_upper() < radius and t.abs_upper() < radius:
        return (u+s, b*(1+t)), probe
    return None, probe


def _words(center, box):
    u, b = box
    results = {}
    for name, value in (("shape1", (-(u-b*center).exp()).exp()), ("shape2", b)):
        if not value.is_finite():
            return None
        # Both parameters are strictly positive. A tiny positive result
        # may round to +0. Treat the floating conversion as a proposal.
        candidate = abs(float(value.mid()))
        if not math.isfinite(candidate):
            return None
        interval = cell(candidate)
        if (candidate != 0 and not value > dyadic(interval.lower)) or not value < dyadic(interval.upper):
            return None
        results[name] = bits(candidate)
    return results


def _support(xs):
    return bool(xs) and all(type(x) is int and 0 <= x < 2**63 for x in xs)


def verify(sample, precisions=PRECISIONS):
    """Return a singleton certificate, a named escape or an explicit deferral."""
    xs = list(sample)
    if not _support(xs):
        return dict(outcome="invalid_input")
    xs.sort()
    record = dict(family="dweibull", inputs=xs)
    gap = xs[-1]-xs[0]
    if gap < 2:
        face = "point_mass" if not gap else ("bernoulli" if xs[0] == 0 else "adjacent")
        return dict(record, outcome="unattained", face=face)
    counts = Counter(xs)
    for precision in precisions:
        with ctx.workprec(precision):
            center, data, sd = _chart(counts)
            if not sd > 0:
                continue
            u, b = arb(0), (1/sd).mid()
            for _ in range(96):
                box, probe = _step(data, u, b)
                if box:
                    words = _words(center, box)
                    if words:
                        return dict(record, outcome="singleton", decision="certified",
                                    precision=precision, words=words,
                                    candidate_in_domain=0 < decode(words["shape1"]) < 1
                                    and decode(words["shape2"]) > 0,
                                    point=[list(map(int, z.man_exp())) for z in (u, b)])
                if probe is None or probe == (u, b):
                    break
                u, b = probe
    return dict(record, outcome="singleton", decision="inconclusive")


def replay(record):
    """Recheck the dyadic point directly, without running the proposal search."""
    xs = record["inputs"]
    if not _support(xs) or xs != sorted(xs) or record["family"] != "dweibull":
        return False
    if xs[-1]-xs[0] < 2:
        return record == verify(xs)
    if record.get("outcome") != "singleton" or record.get("decision") != "certified":
        return False
    with ctx.workprec(record["precision"]):
        center, data, _ = _chart(Counter(xs))
        u, b = (arb(tuple(v)) for v in record["point"])
        if not b > 0:
            return False
        box, _ = _step(data, u, b)
        if not box:
            return False
        words = _words(center, box)
        return bool(words and words == record["words"] and record["candidate_in_domain"] ==
                    (0 < decode(words["shape1"]) < 1 and decode(words["shape2"]) > 0))
