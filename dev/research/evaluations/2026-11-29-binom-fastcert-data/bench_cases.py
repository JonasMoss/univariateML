"""Benchmark samples: the coordinator's near-binomial quantile samples (n = 200,
TASK cert-cost experiment) extended to larger true sizes, the scan report's
stress samples and the three peak witnesses. Writes bench-cases.txt."""
from collections import Counter
from pathlib import Path
from scipy.stats import binom as B
lines = []
def emit(name, xs):
    c = Counter(xs)
    lines.append(name + ' %d ' % len(c) + ' '.join('%d %d' % kv for kv in sorted(c.items())))
for Nt in [50, 200, 1000, 5000, 20000, 100000, 1000000, 10000000]:
    for p in [0.5, 0.2]:
        emit('q%d_p%s' % (Nt, p), [int(B.ppf((i + 0.5) / 200, Nt, p)) for i in range(200)])
emit('w_0_100x177', [0] + [100]*177)
emit('w_0_100x178', [0] + [100]*178)
emit('w_two_interior', [0] + [1999]*3766 + [2000]*150)
emit('golden_like_2_6_6', [2, 6, 6])
for h in [20, 100, 1000, 5000, 1000000]:
    emit('rep_0_%dx%d' % (h, h), [0] + [h]*h)
emit('large_counts', [1000000, 1000001, 1000003, 1000008, 1000011])
Path(__file__).with_name('bench-cases.txt').write_text('\n'.join(lines) + '\n')
