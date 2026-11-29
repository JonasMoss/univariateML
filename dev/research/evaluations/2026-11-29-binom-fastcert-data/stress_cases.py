"""Generate the stress samples (seeded): binomial draws, two- and three-valued
samples near the bimodal region, near-tie two-valued samples, and samples with
m < mean + 1. Writes stress-cases.txt (name distinct v1 c1 ...)."""
import random
from collections import Counter
from pathlib import Path
rng = random.Random(20261129)
lines = []
def emit(name, xs):
    c = Counter(xs)
    if len(c) < 2: return
    n = len(xs); S = sum(xs); Q = sum(x*x for x in xs)
    if n*S + S*S - n*Q <= 0: return          # not underdispersed
    lines.append(name + ' %d ' % len(c) + ' '.join('%d %d' % kv for kv in sorted(c.items())))
for i in range(1500):
    N = int(round(3 * (300/3) ** rng.random())); p = rng.uniform(0.05, 0.95)
    n = rng.choice([2, 3, 5, 10, 20, 50, 100])
    emit('bin%d' % i, [sum(rng.random() < p for _ in range(N)) for _ in range(n)])
for i in range(400):          # two-valued, lower 0 or 1, d in (0.5, 0.56)
    h = rng.randint(20, 400); a = rng.choice([0, 1, 2]); d = rng.uniform(0.5, 0.56)
    nlow = rng.choice([1, 1, 2, 3]); n = max(nlow + 1, round(nlow * h / d))
    emit('two%d' % i, [a]*nlow + [a+h]*(n - nlow))
for i in range(300):          # three-valued near the two-interior shape
    b = rng.randint(30, 300); k1 = rng.randint(1, 3)
    n2 = rng.randint(b, 3*b); n3 = rng.randint(0, n2//5)
    emit('three%d' % i, [0]*k1 + [b-1]*n2 + [b]*n3)
for i in range(300):          # m < mean + 1: mass at the top
    m = rng.randint(3, 500); n = rng.randint(3, 400)
    xs = [m]*(n-1) + [rng.randint(0, m-1)]
    emit('top%d' % i, xs)
Path(__file__).with_name('stress-cases.txt').write_text('\n'.join(lines) + '\n')
print(len(lines))
