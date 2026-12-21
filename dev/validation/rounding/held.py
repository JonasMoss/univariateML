"""One-free-parameter binary64 MLE certificates. Requires python-flint."""
import math
from fractions import Fraction as Q
from sys import float_info

from flint import arb, ctx

from llogistic import reflection
from profiles import NAMES, PRECISIONS
from verifier import OVERFLOW, bits, cell, decode, logistic_center

PARAMS = {f:NAMES[f] for f in ("weibull","gumbel","frechet")}
PARAMS.update(logis=("location","scale"), llogis=("shape","scale"))
REAL = ("gumbel","logis")
LOGISTIC = ("logis","llogis")
CENTER = {"weibull":"scale", "gumbel":"mu", "frechet":"sigma",
          "logis":"location", "llogis":"scale"}
MAX = int(bits(float_info.max),16)


def word(rank):
    # Consecutive signed ranks, with -1 denoting negative zero.
    return decode(f"{rank if rank>=0 else (1<<63)-1-rank:016x}")


def dyadic(q):
    return arb((q.numerator,1-q.denominator.bit_length()))


def exact_signs(x, family, fixed, data):
    """Return a cut comparator for special location/scale fits."""
    if x[0]==x[-1]:
        return lambda c: data[0]-c
    if family=="logis":
        center = logistic_center(x)
        if center is not None:
            return lambda c: center-c
    if family=="llogis":
        product = reflection(x)
        if product is not None:
            return lambda c: product-c*c
    if family in ("weibull","frechet") and fixed.is_integer() and fixed<=16:
        k = int(fixed) * (1 if family=="weibull" else -1)
        moment = sum(v**k for v in data)/len(x)
        return lambda c: k*(moment-c**k)
    return None


def location_score(terms, logistic):
    if not logistic:
        # A single term larger than n dominates all negative terms.
        total = arb(0)
        for t in terms:
            if t > len(terms):
                return arb(1)
            total += t.expm1()
        return total
    # Extract the integer sign sum before accumulating exponentially small
    # tails. This preserves information in a wide gap between the medians.
    balance = 0
    tail = arb(0)
    for t in terms:
        if t > 0 or t < 0:
            direction = 1 if t > 0 else -1
            balance += direction
            e = (-abs(t)).exp()
            tail -= direction*2*e/(1+e)
        else:
            tail += (t/2).tanh()
    return balance+tail


def comparator(x, family, key, fixed, mu):
    real = family in REAL
    logistic = family in LOGISTIC
    # A center is a location on the real axis or a scale on the log axis.
    center = key != CENTER[family]
    data = [Q(v)-Q(mu) for v in x]
    exact = exact_signs(x,family,fixed,data) if center else None
    h = Q(fixed)

    def compare(c):
        """Sign of true public coefficient minus exact dyadic cut c."""
        if not (center and real) and c<=0:
            return 1
        if exact:
            d = exact(c)
            return (d>0)-(d<0)
        if center and (c<data[0] or c>data[-1]):
            return 1 if c<data[0] else -1
        a = c if center else h
        b = h if center else c
        if real:
            terms = [dyadic(a-v)/dyadic(b) for v in data]
        else:
            terms = []
            for v in data:
                gap = dyadic(abs(a-v))/dyadic(min(a,v))
                t = gap.log1p()*dyadic(b)
                signed = t if a>=v else -t
                terms.append(-signed if family=="weibull" else signed)
        if center:
            score = location_score(terms,logistic)
            if family!="weibull":
                score = -score
        else:
            score = arb(-len(x))
            for t in terms:
                if t > len(x)+2 or t < -len(x)-2:
                    # Each summand is nonnegative and this one exceeds n.
                    score = arb(1)
                    break
                score += t*((t/2).tanh() if logistic else t.expm1())
            if not real:
                score = -score
        if score > 0:
            return 1
        if score < 0:
            return -1
        if score.is_zero():
            return 0
        return None
    return compare


def verify(sample, family, *, held, candidate=None, precisions=PRECISIONS):
    """Find or check the free word. Fréchet additionally holds mu (default 0)."""
    names = PARAMS[family]
    held = {k:float(v) for k,v in held.items()}
    mu = held.pop("mu",0.) if family=="frechet" else 0.
    if len(held)!=1 or not held.keys() <= set(names):
        raise ValueError("hold exactly one of "+str(names))
    key,fixed = next(iter(held.items()))
    free = names[1-names.index(key)]
    if family=="frechet":
        held["mu"] = mu
    x = list(map(float,sample))
    if candidate is not None and not math.isfinite(candidate):
        raise ValueError("expected a finite candidate")
    r = dict(family=family,held={k:bits(v) for k,v in held.items()},free=free,
             inputs=list(map(bits,x)),precisions=list(precisions),evaluations=0,
             proposed=None if candidate is None else bits(candidate))
    real = family in REAL
    if (not x or not all(map(math.isfinite,x+list(held.values()))) or
            (not real and min(x)<=mu) or (key not in ("mu","location") and fixed<=0)):
        return dict(r,outcome="invalid_input")
    x.sort()
    if key==CENTER[family] and x[0]==x[-1] and Q(x[0])-Q(mu)==Q(fixed):
        return dict(r,outcome="unbounded")
    r.update(outcome="singleton",decision="inconclusive")
    compare = comparator(x,family,key,fixed,mu)

    def sign(c):
        for p in r["precisions"]:
            if not isinstance(p,int) or p<64:
                raise ValueError("use at least 64 bits")
            r["precision"] = max(p,r.get("precision",0))
            r["evaluations"] += 1
            with ctx.workprec(p):
                d = compare(c)
            if d is not None:
                return d
        return None

    return score_witness(sign, candidate, signed=free in ("mu","location"), record=r)


def score_witness(sign, candidate, *, signed=False, record=None):
    """Find or check a word given the sign of target minus each rational cut.

    Signed targets must be finite and inside the range of binary64 data.
    Positive targets are also checked against the overflow cut.
    """
    r = dict(decision="inconclusive") if record is None else record
    if not signed:
        outside = sign(OVERFLOW)
        if outside is None:
            return r
        if outside>=0:
            return dict(r,decision="out_of_range")
    if candidate is None:
        lo,hi = (-MAX-1 if signed else 0),MAX
        while lo<hi:
            mid = (lo+hi)//2
            cut = cell(word(mid))
            d = sign(cut.upper)
            if d is None:
                return r
            if d>0 or (d==0 and not cut.owns_upper):
                lo = mid+1
            else:
                hi = mid
        candidate = word(lo)
    cut = cell(candidate)
    l,u = sign(cut.lower),sign(cut.upper)
    r.update(candidate=bits(candidate),signs=[l,u])
    if l is not None and u is not None:
        if cut.compare(l,u):
            return dict(r,decision="certified",candidate_in_domain=signed or candidate>0)
        return dict(r,decision="excluded")
    return r


def replay(record):
    proposed = record["proposed"]
    actual = verify(map(decode,record["inputs"]),record["family"],
                    held={k:decode(v) for k,v in record["held"].items()},
                    candidate=None if proposed is None else decode(proposed),
                    precisions=record["precisions"])
    if record!=actual:
        raise ValueError("held witness mismatch")
