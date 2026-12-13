"""Beta negative binomial crossing certificate. Python 3, python-flint 0.9.0."""
from flint import arb as F, ctx

ctx.prec = 128
ctx.threads = 1
M = 100000
w = F(3) / 4


def log_rise(x, n):
    return (x + n).lgamma() - x.lgamma()


def base(t, q, b):
    a, r = t * (1 - q), t * q
    return (log_rise(a, b) - log_rise(t, b)
            + w * (log_rise(r, 60) - log_rise(t + b, 60)))


def witness(t, q, b):
    """Lower bound after adding the outlier, and its b derivative at fixed t,q."""
    a, r = t * (1 - q), t * q
    out = log_rise(a, b) - log_rise(t, b) + log_rise(r, M) - log_rise(t + b, M)
    d0 = (a + b).digamma() - (t + b).digamma()
    slope = d0 + w * ((t + b).digamma() - (t + b + 60).digamma())
    return (base(t, q, b) + out / (4 * M),
            slope + ((a + b).digamma() - (t + b + M).digamma()) / (4 * M))


def ceiling(t, b):
    """Concave tangent over 0 < q < 1. Bisection only selects the tangent."""
    lo, hi = F(0), F(1)
    for _ in range(32):
        q = (lo + hi) / 2
        a, r = t * (1 - q), t * q
        slope = t * (a.digamma() - (a + b).digamma()
                     + w * ((r + 60).digamma() - r.digamma()))
        if slope > 0:
            lo = q
        else:
            hi = q
    return base(t, q, b) + abs(slope)


def require(test):
    if not test:
        raise ArithmeticError("inconclusive comparison")


# At b=2 compare the whole lower region to the t=2000 witness.
left = witness(F(2000), F(45) / 47, F(2))[0]
t = F(1) / 128
require(w * (t * (t + 1) / (60 * 61)).log() < left)
num, den = 1, 128
nodes = []
while num < 400 * den:
    nodes.append(F(num) / den)
    num, den = 17 * num, 16 * den
nodes.append(F(400))
for t in nodes:
    require(ceiling(t, F(2)) + F(23) / 4096 < left)
print("left nodes", len(nodes))

# At b=3 compare the upper region (including infinity) to t=3/2.
right = witness(F(3) / 2, F(2) / 3, F(3))[0]
face = 3 * (F(1) / 16).log() + 45 * (F(15) / 16).log()
require(face + 3 * (F(865) / 804).log() < right)
print("right bound passed")

# At t=400 compare every b to a t=2000 witness.
n = 64
grid = [2 + F(i) / n for i in range(n + 1)]
upper = [ceiling(F(400), b) for b in grid]
for i in range(n):
    mid = (grid[i] + grid[i + 1]) / 2
    height, slope = witness(F(2000), 45 / (45 + mid), mid)
    for j in (i, i + 1):
        require(upper[j] < height + slope * (grid[j] - mid))
print("separator intervals", n)
