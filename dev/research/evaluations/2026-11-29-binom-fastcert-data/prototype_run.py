"""Run the exact-arithmetic prototype on the cost samples and witnesses.

Usage: python3 prototype_run.py  (writes prototype-output.txt next to this file)
"""
import sys
from pathlib import Path
from collections import Counter
import mpmath as mp
from scipy.stats import binom as B

sys.path.insert(0, str(Path(__file__).resolve().parent))
from prototype import Sample, Certificate, point, height, truth  # noqa: E402


def quantile_sample(Ntrue, p, n):
    xs = [int(B.ppf((i + 0.5) / n, Ntrue, p)) for i in range(n)]
    c = Counter(xs)
    v = sorted(c)
    return v, [c[x] for x in v]


def search(sm):
    """Doubling and bisection on the sign of the exact increment, as in the fitter."""
    f = lambda N: point(sm, N + 1)
    lo = hi = sm.m
    it = 0
    while f(hi) > 0:
        lo, hi = hi + 1, 2 * hi
        it += 1
    while hi > lo:
        mid = lo + (hi - lo) // 2
        it += 1
        if f(mid) > 0:
            lo = mid + 1
        else:
            hi = mid
    return hi, it


def dc_lower_bound(sm, best, upto):
    """Size of the set of N that every certificate in the monotone-DC oracle model must query:
    N with D(best) - D(N) < [G(N-1) - G(N)] + [L(N) - L(N+1)]  (report section 4)."""
    n, mu = sm.n, sm.mu
    G = lambda N: n * N * (mu / N + (1 - mu / N) * mp.log1p(-mu / N))
    D = lambda N: height(sm, N) - poisson
    L = lambda N: G(N) - D(N)
    poisson = sm.S * mp.log(mu) - sm.S - sum(c * mp.loggamma(v + 1) for v, c in zip(sm.vals, sm.cnts))
    Dstar = D(best)
    count = 0
    Gp, Lc = G(sm.m), L(sm.m)
    N = sm.m + 1
    Gc = G(N)
    Lc = L(N)
    while N < upto:
        Ln = L(N + 1)
        if Dstar - (Gc - Lc) < (Gp - Gc) + (Lc - Ln):
            count += 1
        Gp, Gc, Lc = Gc, G(N + 1), Ln
        N += 1
    return count


def main():
    out = []
    cases = []
    for Nt in [50, 200, 1000, 5000, 20000]:
        for p in [0.5, 0.2]:
            cases.append(('quantile N=%d p=%s' % (Nt, p), *quantile_sample(Nt, p, 200)))
    cases += [
        ('witness 0^1 100^177', [0, 100], [1, 177]),
        ('witness 0^1 100^178', [0, 100], [1, 178]),
        ('witness 0^1 1999^3766 2000^150', [0, 1999, 2000], [1, 3766, 150]),
        ('(2,6,6)', [2, 6], [1, 2]),
        ('0^1 20^20', [0, 20], [1, 20]),
        ('0^1 100^100', [0, 100], [1, 100]),
        ('0^1 1000^1000', [0, 1000], [1, 1000]),
        ('five counts from 1e6', [10 ** 6 + i for i in range(5)], [1] * 5),
        ('0^1 5000^5000', [0, 5000], [1, 5000]),
    ]
    for name, v, c in cases:
        sm = Sample(v, c)
        if sm.g <= 0:
            out.append('%s: not underdispersed' % name)
            continue
        Nhat, it = search(sm)
        cert = Certificate(sm)
        best, cands = cert.run()
        tr, how = truth(sm, Nhat)
        line = ('%s | k=%d m=%d Nhat=%d search_steps=%d | best=%d cands=%s pattern=%s | %s | truth=%s (%s)'
                % (name, sm.k, sm.m, Nhat, it, best, cands, cert.pattern,
                   ' '.join('%s=%s' % kv for kv in cert.stats.items()), tr, how))
        print(line, flush=True)
        out.append(line)
    Path(__file__).with_name('prototype-output.txt').write_text('\n'.join(out) + '\n')


if __name__ == '__main__':
    main()
