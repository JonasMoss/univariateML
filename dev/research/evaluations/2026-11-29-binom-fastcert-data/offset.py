"""Interior peak offset in two-valued samples (report section 6).

c*(d, beta) is the unique zero on (0, inf) of
  Phi(c) = (d - 1/2)/c - d log(1 + 1/c) + 1/(2 (beta + c)),   beta = b/h.
Compares c* h with the offsets of one zero and k copies of h (beta = 1) found
by the coordinator's 60-digit scan (2026-11-29-binom-peak-gap-data/output.txt).
"""
import mpmath as mp
from pathlib import Path
mp.mp.dps = 30

def cstar(d, beta=1):
    d = mp.mpf(d)
    Phi = lambda c: (d - mp.mpf(1)/2)/c - d*mp.log(1 + 1/c) + (1/(2*(beta + c)) if beta != mp.inf else 0)
    lo, hi = mp.mpf('1e-12'), mp.mpf('1e12')
    assert Phi(lo) > 0 > Phi(hi)
    for _ in range(300):
        mid = mp.sqrt(lo*hi)
        lo, hi = (mid, hi) if Phi(mid) > 0 else (lo, mid)
    return lo

print('c*(d) for beta = 1 and beta = inf:')
for d in ['0.505', '0.51', '0.52', '0.53', '0.54', '0.5425', '0.6', '0.7', '0.8', '0.9']:
    print('  d=%-6s %s  %s' % (d, mp.nstr(cstar(d), 6), mp.nstr(cstar(d, mp.inf), 6)))
src = Path(__file__).resolve().parents[1] / '2026-11-29-binom-peak-gap-data' / 'output.txt'
print('h, k, d, observed offset, c* h, observed/(c* h):')
for line in open(src):
    r = line.split()
    h, k = int(r[0]), int(r[1])
    offs = eval(' '.join(r[3:]).split(']')[0] + ']')
    if len(offs) < 2:
        continue
    d = mp.mpf(h)/(k + 1)
    pred = cstar(d)*h
    print('  %6d %6d %s %5d %9s %s' % (h, k, mp.nstr(d, 5), offs[-1], mp.nstr(pred, 6), mp.nstr(offs[-1]/pred, 4)))
