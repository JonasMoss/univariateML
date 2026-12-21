"""Joint Cauchy rounding witnesses. See the rounding frontier Cauchy note."""
from collections import Counter
from fractions import Fraction as Q
import math

from exact import nearest
from verifier import bits, cell, check_exact, decode


def _three(counts):
    a, b, c = sorted(counts)
    n = sum(counts.values())
    d = (c-b)/(b-a)
    x = Q(n-2*counts[a], 2*counts[c])
    y2 = n*x*(1-x)/(n-2*counts[c])
    factor = d*(c-a)/((x+d)**2+y2)
    return c-factor*(x+d), factor**2*y2


def _moments(counts, m, q):
    """Sum u and u² for u=(t-i√q)/(t+i√q), storing Im divided by √q."""
    a = b = c = d = Q(0)
    for x, k in counts.items():
        t = x-m
        re = (t*t-q)/(t*t+q)
        im = -2*t/(t*t+q)
        a += k*re
        b += k*im
        c += k*(re*re-q*im*im)
        d += k*2*re*im
    return a, b, c, d


def _disk(counts, m, q, r):
    """Exact test of |U| + r |V| ≤ n r - 2 n r²/(1-r)."""
    a, b, c, d = _moments(counts, m, q)
    left = a*a+q*b*b
    right = r*r*(c*c+q*d*d)
    bound = sum(counts.values())*r*(1-3*r)/(1-r)
    gap = bound*bound-left-right
    return gap >= 0 and gap*gap >= 4*left*right


def propose(sample, location, scale, steps=6, precision=128):
    """Refine a nearby seed. Only verify() can accept the resulting witness."""
    counts = Counter(map(Q, map(float, sample)))
    m, s = Q(location), Q(scale)
    if s <= 0 or len(counts) < 3 or precision < 8:
        raise ValueError("need positive scale, three levels and precision ≥ 8")
    unit = Q(1, 2**precision)
    for _ in range(steps):
        n = sum(counts.values())
        a, b, c, d = _moments(counts, m, s*s)
        det = n*n-c*c-s*s*d*d
        # Linearized disk equation n w - V conjugate(w) = U.
        re = ((n+c)*a+s*s*d*b)/det
        im = s*((n-c)*b+d*a)/det
        # Keep the denominator dyadic even after many steps.
        grid = unit*Q(2)**(s.numerator.bit_length()-s.denominator.bit_length())
        m = round((m-2*s*im)/grid)*grid
        s = round(s*(1+2*re)/grid)*grid
        if s <= 0:
            raise ValueError("seed left the upper half-plane")
    return m, s*s, 64*unit


def _ratio(x):
    return [hex(x.numerator), hex(x.denominator)]


def verify(sample, witness=None):
    """Use (location, scale², disk radius) for four or more distinct levels."""
    x = list(map(float, sample))
    w = None if witness is None else tuple(map(Q, witness))
    result = dict(family="cauchy", inputs=list(map(bits, x)),
                  witness=None if w is None else list(map(_ratio, w)),
                  rounding="binary64 nearest-even")
    if not x or not all(map(math.isfinite, x)):
        return dict(result, outcome="invalid_input")
    counts = Counter(map(Q, x))
    twice = 2*max(counts.values())
    if twice > len(x):
        return dict(result, outcome="unbounded")
    if twice == len(x):
        if len(counts) == 2:
            return dict(result, outcome="continuum",
                        diameter=list(map(_ratio, sorted(counts))))
        return dict(result, outcome="unattained")
    result.update(outcome="singleton")
    if w is None:
        if len(counts) != 3:
            return dict(result, decision="inconclusive")
        m, q = _three(counts)
        r = Q(0)
    else:
        m, q, r = w
    if q <= 0 or not 0 <= r <= Q(1, 3) or not _disk(counts, m, q, r):
        return dict(result, decision="inconclusive")

    mu, sigma = nearest(m), nearest(q, sqrt=True)
    if not math.isfinite(mu) or not math.isfinite(sigma):
        return dict(result, decision="inconclusive")
    # Bound |Δlocation| by 2√q r/(1-r) without evaluating the radical.
    cuts = cell(mu)
    width2 = 4*q*r*r/(1-r)**2
    if not (cuts.lower <= m <= cuts.upper and
            cuts.compare((m-cuts.lower)**2-width2, width2-(cuts.upper-m)**2)):
        return dict(result, decision="inconclusive")
    factor = ((1+r)/(1-r))**2
    for endpoint in (q/factor, q*factor):
        if check_exact(sigma, endpoint, sqrt=True, hex_ratio=True)["decision"] != "certified":
            return dict(result, decision="inconclusive")
    return dict(result, decision="certified", candidate_in_domain=sigma > 0,
                location=bits(mu), scale=bits(sigma),
                center=list(map(_ratio, (m, q, r))))


def replay(record):
    w = record["witness"]
    witness = None if w is None else [Q(int(a, 16), int(b, 16)) for a, b in w]
    if verify(map(decode, record["inputs"]), witness) != record:
        raise ValueError("Cauchy witness mismatch")
