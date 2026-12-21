"""Finite checks for three-level Cauchy and fixed-cutoff Huber. Standard library only."""
from collections import Counter
from fractions import Fraction as Q
from itertools import combinations, combinations_with_replacement, product
import math


def cauchy(levels, counts):
    a, b, c = levels
    h, j, k = counts
    n = h+j+k
    d = (c-b)/(b-a)
    x = Q(n-2*h, 2*k)
    y2 = n*x*(1-x)/(n-2*k)
    den = (x+d)**2 + y2
    m = c - d*(c-a)*(x+d)/den
    s2 = (d*(c-a)/den)**2*y2
    assert s2 > 0 and a < m < c
    location = scale = Q(0)
    for t, count in zip(levels, counts, strict=True):
        u = t-m
        location += count*u/(u*u+s2)
        scale += count*(u*u-s2)/(u*u+s2)
    assert location == scale == 0


def sign(q):
    return (q > 0) - (q < 0)


def huber(x, e, counts):
    n = len(x)
    fits = []
    flat = False
    if n % 2 == 0:
        s = e*(sum(x[n//2:])-sum(x[:n//2]))/n
        left, right = x[n//2-1]+e*s, x[n//2]-e*s
        if left <= right:
            flat = left < right
            fits.append((float((left+right)/2), float(s)))
            counts["flat" if flat else "singleton_all_tail"] += 1

    for i in range(n):
        for j in range(i+1, n+1):
            a = sum(x[i:j])/(j-i)
            b = e*((n-j)-i)/(j-i)
            v = sum((y-a)**2 for y in x[i:j])
            t = sum(y-a for y in x[j:]) + sum(a-y for y in x[:i])

            def compare(p, q):
                # Exact sign of p + q*s at the positive root.
                if q == 0:
                    return sign(p)
                z = -p/q
                return sign(q) if z <= 0 else sign(q)*sign(v + e*t*z - n*z*z)

            if i and compare(x[i-1]-a, e-b) > 0:
                continue
            if j < n and compare(x[j]-a, -e-b) < 0:
                continue
            if compare(x[i]-a, e-b) < 0 or compare(x[j-1]-a, -e-b) > 0:
                continue
            s = (float(e*t) + math.sqrt(float((e*t)**2 + 4*n*v)))/(2*n)
            fits.append((float(a)+float(b)*s, s))

    assert fits
    if len(fits) > 1:
        counts["overlapping_splits"] += 1
    mu, scale = fits[0]
    for m, s in fits:
        assert abs(s-scale) < 1e-12
        assert flat or abs(m-mu) < 1e-12
        z = [(float(y)-m)/s for y in x]
        psi = [max(-float(e), min(float(e), y)) for y in z]
        assert abs(sum(psi)) < 1e-11
        assert abs(sum(u*p for u, p in zip(z, psi))-n) < 1e-11
    counts["samples"] += 1


if __name__ == "__main__":
    tested = 0
    for levels in combinations(map(Q, (-5, -3, 0, 1, 2, 7, 12)), 3):
        for counts in product(range(1, 7), repeat=3):
            if 2*max(counts) < sum(counts):
                cauchy(levels, counts)
                tested += 1
    print("Cauchy", tested)
    results = Counter()
    for n in range(2, 7):
        for xs in combinations_with_replacement(map(Q, range(-2, 3)), n):
            if xs[0] != xs[-1]:
                for epsilon in map(Q, (.5, 1., 1.345, 2.)):
                    huber(xs, epsilon, results)
    print("Huber", results)
