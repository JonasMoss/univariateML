"""Exact upper bounds on sup L / L(span uniform). See global_uniform.md."""
from fractions import Fraction as F
from math import prod


def ratio_bound(x):
    """Use the adjacent chords for distinct data. Return a rational."""
    y = sorted(map(F, x))
    if len(y) < 2 or len(set(y)) != len(y):
        raise ValueError("Need at least two distinct observations without ties")
    step = (y[-1]-y[0])/(len(y)-1)
    return prod(step/(b-a) for a, b in zip(y, y[1:]))


def paired_bound_squared(x):
    """Bound the squared ratio even with ties up to half the sample."""
    y = sorted(map(F, x))
    k = len(y)//2
    if k == 0 or any(a == b for a, b in zip(y, y[k:])):
        raise ValueError("Need a nonempty sample without strict majority ties")
    return prod(((y[-1]-y[0])/abs(a-b))**2 for a, b in zip(y, y[k:]+y[:k]))
