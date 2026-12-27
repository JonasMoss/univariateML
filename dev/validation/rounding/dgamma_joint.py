"""Joint discretized gamma certificates with Arb endpoint jets (#90)."""
from collections import Counter
import math

from flint import arb, ctx

from held import dyadic
from verifier import bits, cell, decode

PRECISIONS = (128, 256, 512)
MAX_TERMS = 2048


def _series(a, z):
    """Sum z^j/(a+1)_j and its first two shape derivatives."""
    term = total = arb(1)
    first = second = d = dd = arb(0)
    threshold = arb((1, -ctx.prec))
    for j in range(1, MAX_TERMS+1):
        inv = 1/(a+j)
        term *= z*inv
        first = first*z*inv-term*inv
        second = second*z*inv-2*first*inv
        total += term
        d += first
        dd += second
        if term < total*threshold and 2*z < a+j+1:
            # Subsequent term n is bounded by term*2^-n. Derivative
            # multipliers are bounded by j+n and 2*(j+n)^2.
            err = arb(0, term.abs_upper())
            return total+err, d+(j+2)*err, dd+2*(j*j+4*j+6)*err
    return None


def _derivatives(counts, a, b):
    """Score and negative Hessian in relative shape and rate coordinates."""
    if not (a > 0 and b > 0):
        return None
    # Reject endpoints whose geometric tail test cannot succeed.
    if not 2*b*(max(counts)+1) < a+MAX_TERMS+1:
        return None
    lg = (a+1).lgamma()
    psi = (a+1).digamma()
    trigamma = arb(2).zeta(a+1)
    endpoints = {0: (arb(0),)*6}
    g = h = p = q = r = arb(0)
    for x, w in counts.items():
        for k in (x, x+1):
            if k in endpoints:
                continue
            z = b*k
            series = _series(a, z)
            if series is None:
                return None
            s, d, dd = series
            lz = z.log()
            factor = (a*lz-z-lg).exp()
            u = lz-psi
            # F = P(a,b*k), and b F_b = a*factor.
            endpoints[k] = (factor*s, a*factor*(d+u*s), a*factor,
                            a*a*factor*(dd+2*u*d+(u*u-trigamma)*s),
                            a*factor*(1+a*u), a*factor*(a-1-z))
        f, fa, fb, faa, fab, fbb = (v-u for u, v in zip(endpoints[x], endpoints[x+1]))
        if not f > 0:
            return None
        m, n = fa/f, fb/f
        g += w*m
        h += w*n
        p += w*(m*m-faa/f)
        q += w*(m*n-fab/f)
        r += w*(n*n-fbb/f)
    return g, h, p, q, r


def _step(counts, a, b):
    """Krawczyk inclusion in coordinates (a*(1+s), b*(1+t))."""
    z = _derivatives(counts, a, b)
    if z is None:
        return None, None
    g, h, p, q, r = z
    det = p*r-q*q
    if not det > 0:
        return None, None
    c, d, e = (r/det).mid(), (-q/det).mid(), (p/det).mid()
    if not c*e-d*d > 0:
        return None, None
    da, db = c*g+d*h, d*g+e*h
    norm = max(da.abs_upper(), db.abs_upper())
    damp = max(arb(1), 2*norm)
    probe = (a*(1+da.mid()/damp)).mid(), (b*(1+db.mid()/damp)).mid()
    if not norm < arb((1, -32)):
        return None, probe
    radius = (2*norm+arb((1, -ctx.prec))).upper()
    unit = arb(0, radius)
    scale = 1+unit
    z = _derivatives(counts, a*scale, b*scale)
    if z is None:
        return None, probe
    # Interval derivatives are weighted by the variable shape/rate.
    # Undo the varying factors to recover the fixed chart Hessian.
    _, _, p, q, r = z
    p, q, r = (v/(scale*scale) for v in (p, q, r))
    s = da+(1-c*p-d*q)*unit-(c*q+d*r)*unit
    t = db-(d*p+e*q)*unit+(1-d*q-e*r)*unit
    if s.abs_upper() < radius and t.abs_upper() < radius:
        return (a*(1+s), b*(1+t)), probe
    return None, probe


def _words(box):
    words = {}
    for name, value in zip(("shape", "rate"), box):
        if not value.is_finite() or not value > 0:
            return None
        candidate = float(value.mid())
        if not math.isfinite(candidate):
            return None
        interval = cell(candidate)
        if not value > dyadic(interval.lower) or not value < dyadic(interval.upper):
            return None
        words[name] = bits(candidate)
    return words


def _support(xs):
    return bool(xs) and all(type(x) is int and 0 <= x < 2**63 for x in xs)


def verify(sample, precisions=PRECISIONS):
    """Classify the sample and try to certify both nearest binary64 words."""
    xs = list(sample)
    if not _support(xs):
        return dict(outcome="invalid_input")
    xs.sort()
    record = dict(family="dgamma", inputs=xs)
    gap = xs[-1]-xs[0]
    if gap < 2:
        return dict(record, outcome="unattained", face="point_mass" if not gap else "adjacent")
    counts = Counter(xs)
    for precision in precisions:
        with ctx.workprec(precision):
            # Midpoint moment proposals only. Try a broader start as well.
            mean = arb(sum(xs))/len(xs)+arb(1)/2
            var = sum(w*(arb(k)+arb(1)/2-mean)**2 for k, w in counts.items())/len(xs)
            if not var > 0:
                continue
            for initial in (mean*mean/var, arb(1)):
                a, b = initial.mid(), (initial/mean).mid()
                for _ in range(48):
                    box, probe = _step(counts, a, b)
                    if box:
                        words = _words(box)
                        if words:
                            return dict(record, outcome="singleton", decision="certified",
                                        precision=precision, words=words,
                                        candidate_in_domain=all(decode(v) > 0 for v in words.values()),
                                        point=[list(map(int, z.man_exp())) for z in (a, b)])
                    if probe is None or probe == (a, b):
                        break
                    a, b = probe
    return dict(record, outcome="singleton", decision="inconclusive")


def replay(record):
    """Check a dyadic proposal without repeating the search."""
    xs = record["inputs"]
    if not _support(xs) or xs != sorted(xs) or record["family"] != "dgamma":
        return False
    if xs[-1]-xs[0] < 2:
        return record == verify(xs)
    if record.get("outcome") != "singleton" or record.get("decision") != "certified":
        return False
    with ctx.workprec(record["precision"]):
        a, b = (arb(tuple(v)) for v in record["point"])
        box, _ = _step(Counter(xs), a, b)
        if not box:
            return False
        words = _words(box)
        return bool(words and words == record["words"] and record["candidate_in_domain"] ==
                    all(decode(v) > 0 for v in words.values()))
