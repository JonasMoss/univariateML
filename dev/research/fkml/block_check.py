"""Independent high-precision and exact checks of the block inequalities."""
from fractions import Fraction as F
from math import isqrt
from random import Random

import mpmath as mp

from block_bound import blocks, factors, product, rank_product, verify
from global_bound import log_supremum
from rank_box import U, spacing_bound, witness_product
from shape_cover import S, benchmark

mp.mp.dps = 80


def check(sample):
    x = sorted(sample)
    n = len(x)
    old = log_supremum(x, grouped=False, witnesses=False)
    low, high = log_supremum(x)
    assert old[0] <= low <= high <= old[1]
    z = list(map(mp.mpf, x))
    scale = 5*(z[3*n//4]-z[n//4])/11
    logistic = -n*mp.log(4*scale)-2*mp.fsum(
        mp.log(mp.cosh((v-z[n//2])/(2*scale))) for v in z)
    uniform = -n*mp.log(z[-1]-z[0])
    assert low <= max(logistic, uniform) <= high
    print(f'n={n}: [{old[0]:.4f}, {old[1]:.4f}] -> [{low:.4f}, {high:.4f}]')
    return (high-low)/(old[1]-old[0])


assert verify([0, 1, 3, 4], 0, 3, 1.)
assert verify([0, 2, 3, 4], 0, 3, 1.) is None  # wrong centering
assert verify([0, 4, 6, 10], 0, 3, 1.) is None  # fails put test
# For two spacings the exact centered map sends the middle knot to 1/2.
# P = span**3 / J_middle = 4*left_gap*right_gap*span.
a, e = product([0, 1, 101])
assert F(999999, 1000000)*40400 < a*F(2)**e <= 40400
for n in (100, 1200, 16384):
    rng = Random(114)
    ratio = check([rng.gauss(0, 1) for _ in range(n)])
    if n >= 1200:
        assert ratio < .04

# Check transformed put inequalities and block likelihoods independently.
rng = Random(114)
ticks = sorted(rng.sample(range(1, 2**30), 400))
cuts = [0, 23, 129, 312, len(ticks)-1]
partition = sorted(blocks(ticks, cuts))
assert set(cuts[:-1]) <= {i for i, _, _ in partition}
assert sum(j-i for i, j, _ in partition) == len(ticks)-1
reference = mp.mpf(ticks[-1]-ticks[0])
for i, j, (lo, hi, d) in partition:
    m = j-i
    span = mp.mpf(ticks[j]-ticks[i])
    reference *= ((len(ticks)-1)*span/m)**m
    if m == 1:
        continue
    t = [(v-ticks[i])/span for v in ticks[i+1:j]]
    c = mp.findroot(lambda c: mp.fsum(c*v/(1-v+c*v) for v in t)-(m-1)/2,
                    (mp.mpf(lo)/d, mp.mpf(hi)/d))
    assert lo <= c*d <= hi
    y = [c*v/(1-v+c*v) for v in t]
    for k, v in enumerate(y):
        assert (2*k+1)*v-2*mp.fsum(y[:k]) >= m*v*v
    reference *= mp.fprod((1-v+c*v)**2/c for v in t)
a, e = product(ticks, cuts)
assert reference*.999999 <= mp.mpf(a)*2**mp.mpf(e) <= reference
print('Block product and rank boundaries verified')

# Compare the shared calculation against rebuilding each partition separately.

base = list(blocks(ticks, [0, len(ticks)-1]))
a, e = rank_product(ticks, cuts)
bound = a*F(2)**e
individual = []
for cut in cuts:
    parts = []
    for block in base:
        i, j, _ = block
        if i < cut < j:
            parts.extend(blocks(ticks, [i, cut, j]))
        else:
            parts.append(block)
    exact = F(ticks[-1]-ticks[0])
    for block in parts:
        b, f = factors(ticks, [block])
        exact *= b*F(2)**f
    individual.append(exact)
assert F(999999, 1000000)*min(individual) <= bound <= min(individual)
print('Shared rank calculation verified')

# Check tick-to-witness units separately from the partition calculation.

ticks = ticks[:32]
cuts = [0, 11, 23, 31]
a, e = rank_product(ticks, cuts)
bound = a*F(2)**e
n = len(ticks)
right = 2*S - 2*isqrt(S*S//(n+1)) - S//(n+1)
span = ticks[-1]-ticks[0]
for edge in (False, True):
    left = -S if edge else -right
    width = right-left
    exact = bound
    for v in ticks:
        y = F(left)+F((v-ticks[0])*width, span)
        tick = -(-(y if edge else abs(y))//1)
        exact *= F(width*benchmark(tick, edge), span*S*S)
    rounded = spacing_bound(ticks, edge, cuts)
    assert 0 < rounded <= U*exact <= rounded+1
    a, e = witness_product(ticks, edge)
    assert F(999999, 1000000)*exact/bound <= a*F(2)**e <= exact/bound
print('Witness units checked with and without spacings')
