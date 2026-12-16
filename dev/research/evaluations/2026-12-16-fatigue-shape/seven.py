"""Rational certificate for two changes of the global scale on seven integers.

Run with Python 3, assertions enabled. Floats appear only in the printed summary.
"""
from fractions import Fraction as F
from math import prod

X = (1, 1, 5, 5, 33, 33, 85)
A = sum(X)
B = sum(F(1, x) for x in X)


def score(b, a):
    return sum((b-x)/(b+x) for x in X) + (A/b - b*B)/a**2


def roots(a):
    ends = [F(1, 10), F(7), F(9), F(200)]
    signs = [1, -1, 1, -1]
    assert all(s*score(b, a) > 0 for b, s in zip(ends, signs))
    for lo, hi in (ends[:2], ends[2:]):
        for _ in range(80):
            mid = (lo+hi)/2
            if score(mid, a) > 0:
                lo = mid
            else:
                hi = mid
        yield lo, hi


def series(x):
    assert 1 <= x <= 2
    y = (x-1)/(x+1)
    lower = 2*sum(y**j/j for j in range(1, 36, 2))
    return lower, lower + 2*y**37/(37*(1-y*y))


def log_bounds(x):
    if x < 1:
        lo, hi = log_bounds(1/x)
        return -hi, -lo
    k = 0
    while x > 2:
        x /= 2
        k += 1
    lo, hi = series(x)
    p, q = series(F(2))
    return lo+k*p, hi+k*q


def height(interval, a):
    lo, hi = interval
    lower = log_bounds(prod((lo+x)**2 for x in X)/hi**len(X))[0]
    upper = log_bounds(prod((hi+x)**2 for x in X)/lo**len(X))[1]
    return (lower-(A/lo+hi*B)/a**2)/2, (upper-(A/hi+lo*B)/a**2)/2


def verify(shape, sign):
    a = F(shape)
    left, right = roots(a)
    l, r = height(left, a), height(right, a)
    gap = r[0]-l[1], r[1]-l[0]
    assert all(sign*x > 0 for x in gap)
    assert gap[1]-gap[0] < F(1, 10**15)
    print(shape, *(f'{float(x[0]):.10g}' for x in (left, right, gap)))
    return left, right


if __name__ == '__main__':
    assert len({x + A/B/x for x in X}) == 4
    print('shape  left scale  right scale  log likelihood difference')
    verify('4.4', 1)
    for l, r, direction in [('4.60751229', '4.60751230', -1),
                            ('6.65195565', '6.65195566', 1)]:
        left_l, right_l = verify(l, -direction)
        left_r, right_r = verify(r, direction)
        # As shape increases, the left scale decreases and the right increases.
        if direction < 0:
            assert left_l[1]*right_r[1] < A/B
        else:
            assert left_r[0]*right_l[0] > A/B
    verify('5.5', -1)
    verify('8', 1)
