"""Exact rational proof of the height comparison for two separated gaps."""
from fractions import Fraction as F
from shape import lower_log


def bound(l, h, a, b):
    r, R = F('.962')*l, F('.962')*h
    s = (h-F(1, 44))/(1-F('.607')*(h-F(1, 44)))
    H = F('.962')*(1-h)
    M, m = 1-(1+a)*r, 1-(1+b)*R
    ratio = R/s*(1+a)*(1-s)/M
    if ratio < 1:  # Subdivide before using the positive-log series.
        return F(0)
    B = 2*lower_log(ratio)-1+F('1.19')*s
    return min(m*B, M*B)-F('.125')*h-b*R+l*(H-b*R)*lower_log(H/(b*R))


def prove(l, h, a, b, depth=0):
    if bound(l, h, a, b) > 0:
        return 1, depth
    if depth > 30:
        raise ArithmeticError("inconclusive")
    if h-l > F('.04')*(b-a):
        n = (l+h)/2
        left = prove(l, n, a, b, depth+1)
        right = prove(n, h, a, b, depth+1)
    else:
        n = (a+b)/2
        left = prove(l, h, a, n, depth+1)
        right = prove(l, h, n, b, depth+1)
    return left[0]+right[0], max(left[1], right[1])


if __name__ == '__main__':
    print('leaves and maximum depth', prove(F(1, 44), F('.148'), F(0), F(1)))
