"""Joint discretized normal binary64 certificates using python-flint (#90)."""
from collections import Counter
from fractions import Fraction
import math

from flint import arb, ctx

from held import dyadic
from verifier import bits, cell

PRECISIONS = (128, 256, 512, 1024)


def _chart(xs):
    counts = Counter(xs)
    reflection = xs[0] + xs[-1]
    center = Fraction(reflection + 1, 2)
    symmetric = all(counts[reflection-k] == n for k, n in counts.items())
    data = [(n, arb(k)-dyadic(center), arb(k+1)-dyadic(center))
            for k, n in counts.items()]
    return center, symmetric, data


def _derivatives(data, u, b):
    """Score and negative Hessian for endpoints u+b*x and u+b*y."""
    g = h = p = q = r = arb(0)
    root2 = arb(2).sqrt()
    normalizer = (2*arb.pi()).sqrt()
    for w, x, y in data:
        lo, hi = u+b*x, u+b*y
        # Use the smaller tail when both endpoints have the same sign.
        if lo > 0:
            mass = ((lo/root2).erfc()-(hi/root2).erfc())/2
        else:
            mass = ((-hi/root2).erfc()-(-lo/root2).erfc())/2
        if not mass > 0:
            return None
        a = (-lo*lo/2).exp()/(normalizer*mass)
        z = (-hi*hi/2).exp()/(normalizer*mass)
        gu, gb = z-a, z*y-a*x
        g += w*gu
        h += w*gb
        p += w*(gu*gu + hi*z - lo*a)
        q += w*(gu*gb + hi*z*y - lo*a*x)
        r += w*(gb*gb + hi*z*y*y - lo*a*x*x)
    return g, h, p, q, r


def _step(data, u, b):
    """Test a Newton image in relative inverse scale coordinates (u+s, b*(1+t))."""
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
    if 0 in du and 0 in db:
        probe = None  # extra Newton iterations cannot resolve the residual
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


def _words(center, symmetric, box):
    u, b = box
    if not b > 0:
        return None
    words = {}
    values = {"sd": 1/b}
    if symmetric:
        # Reflection and uniqueness give the exact mean, including midpoint ties.
        candidate = float(center)
        if cell(candidate).decide(center, center) != "certified":
            return None
        words["mean"] = bits(candidate)
    else:
        values["mean"] = dyadic(center)-u/b
    for name, value in values.items():
        if not value.is_finite():
            return None
        candidate = float(value.mid())
        if not math.isfinite(candidate) or (name == "sd" and candidate <= 0):
            return None
        interval = cell(candidate)
        if not (value > dyadic(interval.lower) and value < dyadic(interval.upper)):
            return None
        words[name] = bits(candidate)
    return words


def _support(xs):
    return bool(xs) and all(type(x) is int and -2**63 <= x < 2**63 for x in xs)


def verify(sample, precisions=PRECISIONS):
    """Return a replayable certificate, a limiting face or a deferral."""
    xs = list(sample)
    if not _support(xs):
        return dict(outcome="invalid_input")
    xs.sort()
    record = dict(family="dnorm", inputs=xs)
    gap = xs[-1]-xs[0]
    if gap < 2:
        return dict(record, outcome="unattained", face="point_mass" if not gap else "adjacent")
    for precision in precisions:
        with ctx.workprec(precision):
            center, symmetric, data = _chart(xs)
            mean = sum(w*(x+y)/2 for w, x, y in data)/len(xs)
            variance = sum(w*((x+y)/2-mean)**2 for w, x, y in data)/len(xs)
            if not variance > 0:
                continue
            b = (1/variance.sqrt()).mid()
            u = (-mean*b).mid()
            for _ in range(96):
                box, probe = _step(data, u, b)
                if box:
                    words = _words(center, symmetric, box)
                    if words:
                        return dict(record, outcome="singleton", decision="certified",
                                    precision=precision, words=words, candidate_in_domain=True,
                                    point=[list(map(int, z.man_exp())) for z in (u, b)])
                if probe is None or probe == (u, b):
                    break
                u, b = probe
    return dict(record, outcome="singleton", decision="inconclusive")


def replay(record):
    """Recheck directly from the stored dyadic witness."""
    xs = record["inputs"]
    if not _support(xs) or xs != sorted(xs) or record["family"] != "dnorm":
        return False
    if xs[-1]-xs[0] < 2:
        return record == verify(xs)
    if (record.get("outcome") != "singleton" or record.get("decision") != "certified"
            or record.get("candidate_in_domain") is not True):
        return False
    with ctx.workprec(record["precision"]):
        center, symmetric, data = _chart(xs)
        u, b = (arb(tuple(v)) for v in record["point"])
        if not b > 0:
            return False
        box, _ = _step(data, u, b)
        if not box:
            return False
        words = _words(center, symmetric, box)
        return bool(words and words == record["words"])
