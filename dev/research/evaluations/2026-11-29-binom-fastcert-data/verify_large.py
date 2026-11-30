"""Independent check of the large-size certified fits (validation only).

Uses only results of the theory report (TASK-591, section 4 and 5): exact
integer one-zero gates, and for m <= mean + 1 the rule that a strictly positive
endpoint increment leaves a single simple zero. The increments at the endpoint
and at the claimed crossing are evaluated at 80 digits with the elementary
profile formula and exact binomial log-gamma, independent of the C++ code.
"""
from fractions import Fraction
import mpmath as mp
import json, sys
from pathlib import Path

mp.mp.dps = 80

def ell(vals, cnts, N):
    n = sum(cnts); S = sum(v*c for v, c in zip(vals, cnts))
    mu = mp.mpf(S)/n
    s = sum(c*(mp.loggamma(N+1) - mp.loggamma(v+1) - mp.loggamma(N-v+1)) for v, c in zip(vals, cnts))
    return s + S*mp.log(mu/N) + (n*N - S)*mp.log1p(-mu/N)

def gates(vals, cnts):
    n = sum(cnts); S = sum(v*c for v, c in zip(vals, cnts)); m = max(vals)
    mu = Fraction(S, n)
    out = {}
    out['m_le_mu_plus_1'] = m <= mu + 1
    if mu.denominator == 1:
        out['one_zero'] = 'integer mean'; return out
    c = -(-mu.numerator // mu.denominator)  # ceil
    delta = c - mu
    below = Fraction(sum(k for v, k in zip(vals, cnts) if v < c), n)
    at_or_below = Fraction(sum(k for v, k in zip(vals, cnts) if v <= c), n)
    if not (below < delta < at_or_below):
        out['one_zero'] = 'ceiling count test fails'; return out
    j = n*(c - mu); q = sum(k for v, k in zip(vals, cnts) if v < c)
    A = sum(k*(v - c) for v, k in zip(vals, cnts) if v > c)
    if 2*n*A >= (n - j)**2 or 2*n*A + (j - q)**2 <= (n - j)**2:
        out['one_zero'] = 'upper excess test'; return out
    out['one_zero'] = None
    return out

def bench_cases():
    here = Path(__file__).resolve().parent
    sizes = {l.split()[0]: int(l.split()[6]) for l in open(here / 'bench-native.txt')}
    out = {}
    for line in open(here / 'bench-cases.txt'):
        t = line.split()
        out[t[0]] = (list(map(int, t[2::2])), list(map(int, t[3::2])), sizes[t[0]])
    return out


def main():
    cases = {
        'r1000': ([0, 1000], [1, 1000], 333500),
        'r5000': ([0, 5000], [1, 5000], 8334166),
        'r1e6': ([0, 10**6], [1, 10**6], 333333500000),
        'large': ([1000000, 1000001, 1000003, 1000008, 1000011], [1]*5, 1000023),
        'rep1e7': ([0, 10**7], [1, 10**7], 33333335000000),
        'rep3e7': ([0, 3*10**7], [1, 3*10**7], 300000005000000),
        'top2e9': ([2147483600, 2147483647], [1, 1000], 2147483647),
        'spread2e9': ([2000000000, 2000000100, 2000000200], [1, 50, 1], 2000000497),
    }
    cases.update(bench_cases())
    res = {}
    for name, (v, c, N) in cases.items():
        gt = gates(v, c)
        m = max(v)
        d_end = ell(v, c, m+1) - ell(v, c, m)
        d_in = ell(v, c, N) - ell(v, c, N-1) if N > m else mp.mpf(1)
        d_out = ell(v, c, N+1) - ell(v, c, N)
        proof = None
        if N == m:
            if gt['one_zero'] and d_out < 0:
                proof = 'one-zero gate (%s) and Delta(m) < 0' % gt['one_zero']
        elif gt['one_zero'] and d_in > 0 > d_out:
            proof = 'one-zero gate (%s) and Delta(N-1) > 0 > Delta(N)' % gt['one_zero']
        elif gt['m_le_mu_plus_1'] and d_end > 0 and d_in > 0 > d_out:
            proof = 'm <= mean+1, Delta(m) > 0 and Delta(N-1) > 0 > Delta(N)'
        res[name] = dict(size=N, gate=gt['one_zero'], m_le_mu_plus_1=gt['m_le_mu_plus_1'],
                         delta_m=mp.nstr(d_end, 12), delta_before=mp.nstr(d_in, 12),
                         delta_after=mp.nstr(d_out, 12), unique_global_max=proof)
        print(name, res[name])
    Path(__file__).with_name('verify-large.json').write_text(json.dumps(res, indent=1) + '\n')


if __name__ == '__main__':
    main()
