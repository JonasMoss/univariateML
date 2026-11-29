#!/usr/bin/env python3
"""Independent fixed-point log intervals, witness replays and map checks."""
import argparse
from decimal import Decimal, localcontext
from fractions import Fraction
from functools import lru_cache
from math import comb
import json
from pathlib import Path
from time import perf_counter

from mpmath import iv, mp

PRECISION = 58
SCALE = 10**PRECISION
iv.dps = 75
mp.dps = 90


@lru_cache(maxsize=262144)
def log_ticks(k):
    """Each positive integer logarithm is within two ticks of this center."""
    assert 0 < k < 10**30
    if k == 1:
        return 0
    with localcontext() as ctx:
        ctx.prec = 68
        # Decimal.ln rounds to nearest, and scaling by ten is exact here.
        # A log of any input in this range has magnitude less than 100.
        return int(Decimal(k).ln().scaleb(PRECISION))


def log_sum(terms):
    center = sum(weight*log_ticks(k) for k,weight in terms)
    radius = 2*sum(abs(weight) for _,weight in terms)
    return center-radius, center+radius


def sign(bounds):
    lo, hi = bounds
    return (lo > 0)-(hi < 0)


def increment(sample, z):
    n = sum(sample.values())
    d = sum((z-x)*c for x,c in sample.items())
    f = d+n
    terms = [(f,f), (d,-d), (n*(z+1),-n*(z+1)), (n*z,n*z)]
    terms += [(z+1,n)] + [(z+1-x,-c) for x,c in sample.items()]
    return log_sum(terms)


def score(sample, z):
    n = sum(sample.values())
    mean = Fraction(sum(x*c for x,c in sample.items()),n)
    q = (z-mean)/z
    lo, hi = log_sum([(q.numerator,n),(q.denominator,-n)])
    floor = 0
    terms = 0
    num, den = z.numerator,z.denominator
    for x,c in sample.items():
        floor += sum((SCALE*den*c)//(num-j*den) for j in range(x))
        terms += x
    return lo+floor, hi+floor+terms


def bounds_sum(values):
    lo = hi = 0
    for start,end in values:
        lo += start
        hi += end
    return lo,hi


def decimal_interval(bounds):
    lo,hi = bounds
    with localcontext() as ctx:
        ctx.prec = 80
        return [str(Decimal(t).scaleb(-PRECISION)) for t in (lo,hi)]


def exact_height(sample, z):
    n = sum(sample.values())
    failures = sum((z-x)*c for x,c in sample.items())
    numerator = failures**failures
    for x,c in sample.items():
        numerator *= comb(z,x)**c
    return Fraction(numerator,(n*z)**(n*z))


def independent_increment(sample, z):
    n = sum(sample.values())
    d = Fraction(sum((z-x)*c for x,c in sample.items()),n)
    u = iv.mpf(d.numerator)/d.denominator
    a = iv.mpf(z)
    # Different expression and precision from the fixed-point log sum.
    atom = sum(c*iv.ln((u+1)/(a+1-x)) for x,c in sample.items())
    return atom+n*(u*iv.ln(1+1/u)-a*iv.ln(1+1/a))


def independent_score(sample, z):
    n = sum(sample.values())
    mean = mp.mpf(sum(x*c for x,c in sample.items()))/n
    z = mp.mpf(z.numerator)/z.denominator
    return sum(c*(mp.digamma(z+1)-mp.digamma(z-x+1)) for x,c in sample.items()) + n*mp.log1p(-mean/z)


def independent_height(sample, point):
    n = sum(sample.values())
    z = mp.mpf(point.numerator)/point.denominator
    mu = mp.mpf(sum(x*c for x,c in sample.items()))/n
    return (n*(mp.loggamma(z+1)+(z-mu)*mp.log(z-mu)-z*mp.log(z))
            -sum(c*mp.loggamma(z-x+1) for x,c in sample.items()))


def as_iv(q):
    return iv.mpf(q.numerator)/q.denominator


def continuous_height(sample, lo, hi):
    """Profile relative to the feasible endpoint on an entire rational box."""
    m = max(sample)
    n = sum(sample.values())
    mu = Fraction(sum(x*c for x,c in sample.items()),n)
    z = iv.mpf([as_iv(lo).a, as_iv(hi).b])
    delta = z-m
    atom = sum(c*sum(iv.ln(1+delta/(m-j)) for j in range(x))
               for x,c in sample.items())
    def h(x):
        return x*iv.ln(x)
    center = n*(h(z-as_iv(mu))-h(z)-h(as_iv(m-mu))+h(iv.mpf(m)))
    return atom+center


def isolate(sample, left, right):
    a,b = Fraction(left),Fraction(right)
    direction = sign(score(sample,a))
    assert direction and sign(score(sample,b)) == -direction
    for _ in range(40):
        mid = (a+b)/2
        s = sign(score(sample,mid))
        assert s
        if s == direction:
            a = mid
        else:
            b = mid
    assert mp.sign(independent_score(sample,a)) == direction
    assert mp.sign(independent_score(sample,b)) == -direction
    return a,b


def point_decimal(q):
    # All witness brackets are dyadic and fit exactly at this precision.
    with localcontext() as ctx:
        ctx.prec = 70
        return str(Decimal(q.numerator)/q.denominator)


def witness(sample, offsets, continuous_brackets, expected, use_exact):
    m = max(sample)
    n = sum(sample.values())
    mu = Fraction(sum(x*c for x,c in sample.items()),n)
    v = sum(Fraction(c,n)*(x-mu)**2 for x,c in sample.items())
    assert 0 < v < mu
    signed = {}
    for s,direction in zip(offsets,expected,strict=True):
        z = m+s
        bounds = increment(sample,z)
        assert sign(bounds) == direction
        if use_exact:
            ea,eb = exact_height(sample,z),exact_height(sample,z+1)
            assert (eb > ea)-(eb < ea) == direction
        else:
            check = independent_increment(sample,z)
            assert (check.a > 0 if direction > 0 else check.b < 0)
        signed[z] = decimal_interval(bounds)
    changes = [(t,after) for s,t,before,after in
               zip(offsets,offsets[1:],expected,expected[1:])
               if s+1 == t and before == 1 and after == -1]
    peaks = ([m] if expected[0] < 0 else [])+[m+t for t,_ in changes]
    assert len(peaks) == 2
    a,b = peaks
    height = bounds_sum(increment(sample,z) for z in range(a,b))
    assert sign(height)
    if use_exact:
        ea,eb = exact_height(sample,a),exact_height(sample,b)
        assert (eb > ea)-(eb < ea) == sign(height)
    else:
        independent = sum(independent_increment(sample,z) for z in range(a,b))
        assert (independent.a>0 if sign(height)>0 else independent.b<0)
    score_signs = {}
    roots = []
    for left,right in continuous_brackets:
        for z in (m+left,m+right):
            score_signs[z] = decimal_interval(score(sample,Fraction(z)))
        roots.append(isolate(sample,m+left,m+right))
    first = continuous_height(sample,*roots[0]) if len(roots) == 3 else iv.mpf(0)
    diff = continuous_height(sample,*roots[-1])-first
    assert diff.a>0 or diff.b<0
    real_a = sum(roots[0])/2 if len(roots) == 3 else Fraction(m)
    real_b = sum(roots[-1])/2
    independent_gap = independent_height(sample,real_b)-independent_height(sample,real_a)
    assert mp.sign(independent_gap) == (1 if diff.a>0 else -1)
    return dict(sample=sample, n=n, mean=str(mu), variance=str(v), gap=str(mu-v),
                increment_intervals=signed, integer_peaks=peaks,
                integer_winner=b if sign(height)>0 else a,
                integer_peak_fitted_p=[str(mu/z) for z in peaks],
                integer_peak_difference=decimal_interval(height),
                score_intervals=score_signs,
                continuous_roots=[[point_decimal(lo),point_decimal(hi)] for lo,hi in roots],
                continuous_peak_difference=str(diff),
                integer_independent_check='exact rational' if use_exact else 'mpmath.iv, 75 digits',
                continuous_independent_check='90-digit digamma and log-gamma')


def first_continuous_witness():
    sample = {1:1,16:23}
    m = max(sample)
    n = sum(sample.values())
    mu = Fraction(sum(x*c for x,c in sample.items()),n)
    v = sum(Fraction(c,n)*(x-mu)**2 for x,c in sample.items())
    assert 0 < v < mu
    middle = next(Fraction(m)+Fraction(i,64) for i in range(1,17)
                  if sign(score(sample,Fraction(m)+Fraction(i,64)))>0)
    roots = [isolate(sample,m,middle),isolate(sample,middle,m+1)]
    peak_gain = continuous_height(sample,*roots[-1])
    assert peak_gain.a > 0
    assert independent_height(sample,sum(roots[-1])/2) > independent_height(sample,Fraction(m))
    check = increment(sample,m)
    assert sign(check) < 0
    assert exact_height(sample,m+1) < exact_height(sample,m)
    return dict(sample=sample, n=n, mean=str(mu), variance=str(v),
                score_points=[point_decimal(q) for q in (Fraction(m),middle,Fraction(m+1))],
                score_intervals=[decimal_interval(score(sample,q))
                                 for q in (Fraction(m),middle,Fraction(m+1))],
                continuous_roots=[[point_decimal(lo),point_decimal(hi)] for lo,hi in roots],
                continuous_peak_difference=str(peak_gain),
                first_integer_increment=decimal_interval(check))


def gamma_enclosure():
    # The positive-real Euler--Maclaurin remainder in H_m is bounded
    # in magnitude by the next Bernoulli term.
    m = 1024
    h_floor = sum(SCALE//k for k in range(1,m+1))
    correction = (Fraction(1,2*m)-Fraction(1,12*m**2)+Fraction(1,120*m**4)
                  -Fraction(1,252*m**6)+Fraction(1,240*m**8))
    log_lo,log_hi = log_sum([(m,1)])
    lo = Fraction(h_floor-log_hi,SCALE)-correction
    hi = Fraction(h_floor+m-log_lo,SCALE)-correction+Fraction(1,132*m**10)
    center = Fraction("0.5772156649015328606065120900824")
    assert center-Fraction(1,10**28) < lo < hi < center+Fraction(1,10**28)
    return decimal_interval(((lo*SCALE).__floor__(),(hi*SCALE).__ceil__()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output',type=Path)
    args = parser.parse_args()
    start = perf_counter()
    sample = {0:1,14999:28096,15000:1698}
    smallest = {0:1,54:93}
    out = dict(
        interior=witness(sample, [0,1,2,3,4,5,6,7,8],
                         [(0,2),(2,5),(5,12)],
                         [1, -1, -1, -1, 1, 1, 1, 1, -1], False),
        smallest=witness(smallest,[0,1,2],[(0,1),(1,3)],[-1,1,-1],True))
    out['continuous_smallest'] = first_continuous_witness()
    out['euler_gamma_enclosure'] = gamma_enclosure()
    out['elapsed'] = perf_counter()-start
    args.output.write_text(json.dumps(out,indent=2)+'\n')


if __name__ == '__main__':
    main()
