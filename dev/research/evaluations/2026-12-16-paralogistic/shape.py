"""Reproduce the seven analytic lower bounds in the shape proof using rationals."""
from fractions import Fraction as F


def lower_log(x):
    """Lower bound for log(x) for rational x >= 1."""
    assert x >= 1

    def series(y):
        t = (y-1)/(y+1)
        return 2*sum(t**j/j for j in range(1, 21, 2))

    n = 0
    while x > 2:
        x /= 2
        n += 1
    return n*series(F(2)) + series(x)


def bound(l, h):
    u, z = F('.138'), F('1.31')
    m = 1-u
    L = (1-F('1.98')*l)/(F('4.2')+F('1.5')*l)
    x = m*u*L/(1-m*u*F('.51'))
    y = u**2*h/(1-u**2*L)
    A = 2*(1-x)+2*z*(1-u**2*L)*(1-x-y)+z**2*(1-x)*(1-y)*l
    B = 2*(1-y)
    b = 1-u**2*L-m*u*h
    V = 1+u**2*(l-L)
    C = (1-m*u*h)*(1-u**2*L)*A/(m*u**3)
    R = max(l, min(h, (V+b)/(B*(V+2*b))))
    assert R > 0 and B*R < 1
    return u*(b*lower_log(C/(R*(1-B*R))) + V*lower_log(V/(u**2*R)))


if __name__ == '__main__':
    ends = [F(n, 100) for n in (0, 25, 30, 34, 37, 40, 45, 51)]
    for left, right in zip(ends, ends[1:]):
        value = bound(left, right)
        assert value > 2
        print(left, right, 'lower bound in ten-thousandths', int(value*10000))
