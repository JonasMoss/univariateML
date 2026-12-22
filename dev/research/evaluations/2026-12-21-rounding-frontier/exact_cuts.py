"""Research controls for positive binary64 words. Run with Python 3.11 and mpmath."""
from collections import Counter
from fractions import Fraction as Q
import math
import random
import struct

import mpmath as mp

STOP = 0x7ff0000000000000


def value(w):
    if w == STOP:
        return Q(2**1024)  # virtual neighbor for the overflow cut
    return Q(struct.unpack(">d", w.to_bytes(8, "big"))[0])


def cut(w):
    return (value(w) + value(w + 1)) / 2


def sign(q):
    return (q > 0) - (q < 0)


def above(s, w):
    return s > 0 or (s == 0 and w % 2 == 1)


def nearest(compare):
    """compare(c) gives the exact sign of the positive target minus c."""
    lo, hi = 0, STOP
    while lo < hi:
        w = (lo + hi) // 2
        if above(compare(cut(w)), w):
            lo = w + 1
        else:
            hi = w
    return lo


def student(xs, mu, nu, sd):
    """Fixed location, fixed degrees of freedom. sd selects the std coordinates."""
    r = [(Q(x) - Q(mu))**2 for x in xs]
    n, k = len(r), r.count(0)
    v = Q(nu)
    b = v - (2 if sd else 0)
    assert n and b > 0
    if v * (n-k) <= k:
        return "unbounded" if v * (n-k) < k else "unattained"

    def compare(c):
        z = b*c*c
        return sign((1+v)*sum(a/(a+z) for a in r) - n)

    word = nearest(compare)
    tie = False
    for w in (word-1, word):
        if 0 <= w < STOP:
            # Independent product rule for P(z) = product_i (z+r_i).
            z = b*cut(w)**2
            p, dp = Q(1), Q(0)
            for a in r:
                p, dp = p*(z+a), p + dp*(z+a)
            numerator = n*v*p - (v+1)*z*dp
            assert above(sign(numerator), w) == (w < word)
            tie |= numerator == 0
    if word in (0, STOP):
        return "underflow" if word == 0 else "overflow"
    return "midpoint" if tie else "strict"


def fatigue(t):
    """Exact comparisons for positive, nonconstant rational excesses t."""
    n = len(t)
    assert n and min(t) > 0 and min(t) != max(t)
    a, h = sum(t)/n, n/sum(1/x for x in t)

    def scale(b):
        return sign((b-h)**2 + h*(a-h) + (h-b)*n/sum(1/(x+b) for x in t))

    def shape(c):
        m = h*(2+c*c)/2
        d = m*m - a*h
        if d < 0:
            return 1
        p = v = Q(0)
        for x in t:
            den = x*x + 2*m*x + a*h
            p += (x+m)/den
            v += 1/den
        u = h*c*c*(m*p-d*v) + n*(h-m)
        w = h*c*c*(p-m*v) - n
        return sign(u*u-d*w*w)

    return shape, scale


def reference(t):
    """High-precision cross-check by bisection, without eliminating the shape cut."""
    x = [mp.mpf(q.numerator)/q.denominator for q in t]
    n = len(x)
    a, h = sum(x)/n, n/sum(1/z for z in x)
    lo, hi = h, (a+h)/2
    for _ in range(320):
        b = (lo+hi)/2
        f = (b-h)**2 + h*(a-h) + (h-b)*n/sum(1/(z+b) for z in x)
        if f > 0:
            lo = b
        else:
            hi = b
    return mp.sqrt(sum((z-b)**2/(z*b) for z in x)/n), b


def check():
    rng = random.Random(663)
    tiny, top = math.ulp(0.), math.nextafter(math.inf, 0.)
    cases = [([rng.randrange(-16, 32)/16 for _ in range(7)], 0., nu, sd)
             for nu, sd in [(1, False), (.5, False), (4, False), (3, True), (5, True)]
             for _ in range(20)]
    cases.extend((xs, mu, 1, False) for xs, mu in [
        ([0, 1], 0), ([0, 0, 1], 0), ([1], -2.**-53), ([1], -3*2.**-53),
        ([top], -top), ([0, tiny, tiny], 0), ([0, 0, tiny, tiny, tiny], 0),
        ([tiny, 1, top], 0), ([1, 2, 3], 0), ([0, 1, 2], 0),
        ([0, 0, 1, 1], 0), ([0, 0, 0], 0)])
    results = Counter(student(*case) for case in cases)
    assert results == dict(strict=104, midpoint=2, overflow=1, underflow=1,
                           unbounded=2, unattained=2)
    print("Student", results)

    rng = random.Random(5432)
    samples = [[Q(1), Q(math.nextafter(1., 2.))], [Q(1), Q(16)], [Q(1), Q(2), Q(3)]]
    for _ in range(80):
        samples.append([Q(rng.randint(1, 90), 2**rng.randint(0, 10))
                        for _ in range(rng.randrange(3, 11))])
    with mp.workdps(110):
        for t in samples:
            for compare, ref in zip(fatigue(t), reference(t), strict=True):
                word = nearest(compare)
                assert value(word) == Q(float(ref)), (t, word, ref)
    shape, scale = fatigue(samples[1])
    assert shape(Q(3, 2)) == scale(Q(4)) == 0
    print("Birnbaum-Saunders", len(samples), "pairs matched high precision")


if __name__ == "__main__":
    check()
