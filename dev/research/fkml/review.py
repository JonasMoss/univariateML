"""Challenge FKML collapse and held-location contact claims without fitting."""

import math
from fractions import Fraction as F
from itertools import product
import numpy as np


def charts():
    """Check both inverse-affine displacement identities in all 15 restrictions."""
    shapes = [-1, 0, F(1, 3), F(1, 2), F(3, 5), F(9, 10), 1]
    cases = 0
    for a, b in product(shapes, repeat=2):
        for mask in range(1, 16):
            # True location 3 and scale 2, perturb every unheld variable.
            mu = 3 + F(bool(mask & 1), 13)
            sigma = 2 + F(bool(mask & 2), 7)
            P, B = 2/sigma, (mu-3)/sigma
            for t, sign, bit in ((a, -1, 4), (b, 1, 8)):
                if t < F(1, 2):
                    continue
                fitted = t - F(bool(mask & bit), 19)
                physical = sign * (mu + sign*sigma/fitted - (3 + sign*F(2, t)))
                k = t * (1/fitted + sign*B) - P
                assert P*physical*t/2 == k
                cases += 1
    print(f"{cases} exact endpoint identities checked across all 15 hold patterns")


def transition():
    # Opposite shape one. The exact gap for p=1/n is p^t/t + p.
    # Dividing by p^t/t leaves 1+n^(t-1)*t.
    n = 10**6
    fixed = .99
    moving = 1 - 1/math.log(n)
    print(f"Gap ratios at n={n}: fixed .99 gives {1+fixed*n**(fixed-1):.6f}, "
          f"drifting shape gives {1+moving*n**(moving-1):.6f}")
    assert abs(moving*n**(moving-1)-moving/math.e) < 1e-14


def collapse():
    """X=(-1,0), shapes (-1,1). The inverse at z <= 1 solves u+1-1/u=z."""
    def density(z):
        u = 2 / (1 - z + math.hypot(1 - z, 2))
        return u*u / (1 + u*u)

    for movable, ceiling in [(False, (5-math.sqrt(5))/10), (True, .5)]:
        for s in [1e-3, 1e-6, 1e-9]:
            shift = int(movable)  # mu=-shift*s puts zero at the upper edge
            product = density(-1/s + shift) * density(shift) / s**2
        assert abs(product-ceiling) < 1e-8
        print(f"movable={movable}: path at 1e-9 {product:.10f}, ceiling {ceiling:.10f}")


def witness(u):
    # Orient the sample so the longer radius is on the left.
    y = 2 * u
    y = np.where(y.min(axis=1, keepdims=True) > 2-y.max(axis=1, keepdims=True),
                 2-y, y)
    n = y.shape[1]
    m = y.min(axis=1, keepdims=True)
    k = 2-y.max(axis=1, keepdims=True)
    s = 1-k
    assert (s > 0).all()
    a = s / (1-m+n**-2.)
    # Solve x=p^a/a+p on [0,1]. The piece at p=1 uses the inclusive
    # endpoint density and does not require evaluating a vanishing power.
    x = (y-m+n**-2.) / s
    lo, hi = np.zeros_like(x), np.ones_like(x)
    for _ in range(53):
        mid = (lo+hi)/2
        smaller = mid**a/a + mid < x
        lo = np.where(smaller, mid, lo)
        hi = np.where(smaller, hi, mid)
    assert np.max(np.abs(hi**a/a+hi-x)) < 2e-12
    gain = (n*np.log((1-m)/s)).ravel() - np.log1p(np.expm1((a-1)*np.log(hi))/2).sum(axis=1)
    return gain, (n*(k-m)/2).ravel()


def held_location():
    rng = np.random.default_rng(114)
    for n in (64, 512, 4096):
        gains, target = witness(rng.random((400, n)))
        error = np.median(np.abs(gains-target))
        print(f"n={n:4}: {sum(gains > 0)}/400 improve on best centered uniform, "
              f"median absolute gain error {error:.6f}")
        if n == 4096:
            assert sum(gains > 0) > 375 and error < .05


if __name__ == "__main__":
    charts()
    transition()
    collapse()
    held_location()
