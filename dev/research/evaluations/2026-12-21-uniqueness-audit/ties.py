#!/usr/bin/env python3
"""Exact ties between different global fits of the two urn families.

Every reported tie is an equality of rational likelihoods, and every other fit is
excluded. Large populations are excluded by comparison with the limit model:
  hyper  at fixed m: P(x) <= Binomial(x; m, k/N) N^m/(N)_m
  nhyper at fixed r: P(x) <= NegBinomial(x; r, m/N) N^x/(N)_x
Both factors decrease to one in N. The hypergeometric search with everything free
also needs a bound for large designs, given in all_free_hyper. Floating point only
screens candidates there, with margins far above its error. Needs numpy and scipy.
"""
from fractions import Fraction as F
from math import comb, log, prod

import numpy as np
from scipy.special import gammaln as g


def fall(n, k):
    return prod(range(n - k + 1, n + 1))


def hyper(x, N, m, k):
    return F(comb(m, x) * comb(N - m, k - x), comb(N, k)) if x <= k else F(0)


def nhyper(x, N, m, r):
    """x draws until the white ball number r, with m white balls among N."""
    return F(comb(x - 1, r - 1) * comb(N - x, m - r), comb(N, m)) if r <= m and r <= x <= N - m + r else F(0)


def like(law, s, p):
    return prod((law(x, *p) for x in s), start=F(1))


def winners(law, s, fits):
    values = {p: like(law, s, p) for p in fits}
    best = max(values.values())
    return best, sorted(p for p, v in values.items() if v == best)


def nhyper_free(s, rs, fixed_m=None):
    """All winners over N, m and r in rs. With m held, the limit bound uses p=m/N,
    which increases in p below 1/mean, so it decreases in N from m*mean on."""
    n, S, N = len(s), sum(s), max(s)
    fits, best = [], F(0)
    while True:
        ms = range(1, N + 1) if fixed_m is None else [fixed_m]
        new = [(N, m, r) for m in ms for r in rs if r <= m <= N]
        fits += new
        best = max([best] + [like(nhyper, s, p) for p in new])
        N += 1
        factor = prod(F(N**x, fall(N, x)) for x in s)
        ps = {r: F(n * r, S) if fixed_m is None else F(fixed_m, N) for r in rs}
        ready = fixed_m is None or N * n > fixed_m * S
        if ready and best and all(factor * prod(comb(x - 1, r - 1) * p**r * (1 - p)**(x - r) for x in s) < best
                                  for r, p in ps.items()):
            return (*winners(nhyper, s, fits), N)


def all_free_hyper(s, tied):
    n, S, M = len(s), sum(s), max(s)
    B = like(hyper, s, tied)
    b, fact = log(B), sum(g(x + 1) for x in s)
    # Swap m and k so that m <= k. For m >= Q put lam=mk/N. Then N >= Q and
    #   P(x) <= N^x/(N)_x lam^x/x! exp(-(k-x)(m-x)/(N-x)),
    #   (k-x)(m-x)/(N-x) >= lam - x(k+m)/(N-x) >= lam - 2 x lam/(Q-M).
    Q = 100
    c = n - 2 * S / (Q - M)
    bound = sum(x * log(Q) - (g(Q + 1) - g(Q - x + 1)) for x in s) - fact + S * log(S / c) - S
    assert c > 0 and bound < b - 1e-3
    found, checked = set(), 0
    for m in range(M, Q):
        p = S / (n * m)
        face = sum(g(m + 1) - g(x + 1) - g(m - x + 1) + x * log(p) + ((m - x) * log(1 - p) if m > x else 0) for x in s)
        assert face < b - 1e-6

        def over(N):
            return face + n * (m * log(N) - (g(N + 1) - g(N - m + 1))) >= b - 1e-6
        hi = m
        while over(hi):
            hi *= 2
        N = np.arange(m, hi + 1)

        def ll(k):
            out = np.zeros(len(N))
            for x in s:
                ok = (k >= x) & (N - m - k + x >= 0)
                kk = np.where(ok, k, x)
                rest = np.where(ok, N - m - kk + x, 0)
                out += np.where(ok, g(m + 1) - g(x + 1) - g(m - x + 1) + g(N - m + 1) - g(kk - x + 1) - g(rest + 1)
                                - (g(N + 1) - g(kk + 1) - g(N - kk + 1)), -np.inf)
            return out
        # At fixed N and m the ratio of successive likelihoods in k decreases, so bisect for the peak.
        lo, up = np.full(len(N), M), np.maximum(N - m + min(s), M)
        while (up > lo).any():
            q = (lo + up) // 2
            rising = (lo < up) & (ll(q + 1) > ll(q))
            lo, up = np.where(rising, q + 1, lo), np.where(rising, up, np.minimum(up, q))
        for d in range(-2, 3):
            k = np.maximum(lo + d, 0)
            checked += len(N)
            found |= {(int(N[i]), m, int(k[i])) for i in np.where(ll(k) > b - 1e-8)[0]}
    found |= {(N, k, m) for N, m, k in found}
    assert all(like(hyper, s, p) <= B for p in found)
    return B, sorted(p for p in found if like(hyper, s, p) == B), checked


if __name__ == '__main__':
    best, fits, checked = all_free_hyper((2, 2, 4), (13, 5, 7))
    print('hyper all free (2,2,4) (N,m,k):', fits, best, f'{checked} fits screened')
    assert fits == [(13, 5, 7), (13, 7, 5), (15, 5, 8), (15, 8, 5)]
    best, fits, cut = nhyper_free((2, 4, 5), (1, 2))
    print('nhyper all free (2,4,5) (N,m,r):', fits, best, f'N<{cut}')
    assert fits == [(5, 2, 2), (6, 3, 2)]
    from itertools import combinations_with_replacement as multisets
    for s in ((0, 3), (1, 3), (0, 1, 2), (0, 1, 3), (1, 1, 3), (1, 2, 3)):
        for N in range(max(s), 12):
            best, fits = winners(hyper, s, [(N, m, k) for m in range(N + 1) for k in range(1, N + 1)])
            if best and len({tuple(sorted(p[1:])) for p in fits}) > 1:
                print('hyper N held', s, fits, best)
                break
        else:
            continue
        break
    samples = [s for n in (2, 3) for s in multisets(range(1, 8), n) if len(set(s)) > 1]
    for s in samples:
        for N in range(max(s), 10):
            best, fits = winners(nhyper, s, [(N, m, r) for m in range(1, N + 1) for r in range(1, min(s) + 1)])
            if best and len(fits) > 1:
                print('nhyper N held', s, fits, best)
                break
        else:
            continue
        break
    for s in samples:
        for m in range(1, 7):
            rs = range(1, min(min(s), m) + 1)
            best, fits, cut = nhyper_free(s, rs, m)
            if len(fits) > 1:
                print('nhyper m held', s, fits, best, f'N<{cut}')
                break
        else:
            continue
        break
