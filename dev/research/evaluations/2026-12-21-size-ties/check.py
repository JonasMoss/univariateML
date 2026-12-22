#!/usr/bin/env python3
"""Size ties for the all-free binomial (issue #77) and the Conway-Maxwell-binomial `cmb`.

Usage:  python3 check.py [X [Nlo Nhi]]   default X = 60, about 10 s. The README range X = 120 takes about
        4 minutes in chunks: check.py 120 2 60, check.py 120 60 90, check.py 120 90 105, check.py 120 105 120.

Part 1 checks the prime-by-prime tie identity on random histograms, then searches every pair of sizes
N < N' <= X for the arithmetic data a tie needs (README, Theorem 2) and asserts that there is none. The
search prunes with floats, widened by a relative EPS, and re-checks every leaf in exact rationals; it is
cross-checked against a brute-force enumeration with relaxed ranges, where candidates do exist.
Part 2 enumerates rational cmb laws (integer nu, rational odds r/s) and asserts that no two at different
sizes share both mean and entropy. Means are compared exactly; entropies with Arb balls when python-flint
is available, otherwise with mpmath at 60 digits (then the entropy claim is only numerical).
Standard library only, plus python-flint or mpmath.
"""
import random
import sys
import time
from fractions import Fraction as F
from functools import lru_cache
from math import comb, gcd, log, floor

EPS = 1e-9


def primes_upto(n):
    s = bytearray([1]) * (n + 1)
    s[:2] = b'\0\0'
    for i in range(2, int(n**0.5) + 1):
        if s[i]:
            s[i * i::i] = bytearray(len(s[i * i::i]))
    return [i for i in range(n + 1) if s[i]]


def v(q, k):
    c = 0
    while k % q == 0:
        k //= q
        c += 1
    return c


@lru_cache(maxsize=None)
def vf(q, n):  # v_q(n!)
    r = 0
    while n:
        n //= q
        r += n
    return r


# ---------------------------------------------------------------- Part 1: binomial

def log_profile(hist, N):
    """Per-observation profiled binomial log likelihood at size N (float), hist = {x: count}."""
    n = sum(hist.values())
    mu = F(sum(x * c for x, c in hist.items()), n)
    t = N - mu
    e = sum(c * log(comb(N, x)) for x, c in hist.items()) / n
    return e + float(mu) * log(mu) + (float(t) * log(t) if t else 0.0) - N * log(N)


def tie_vector(hist, N, D):
    """For each prime q <= N', the rational coefficient of log q in n^{-1} log L(N') - n^{-1} log L(N)."""
    n = sum(hist.values())
    mu = F(sum(x * c for x, c in hist.items()), n)
    Np = N + D
    out = {}
    t, tp = N - mu, Np - mu
    extra = {p for r in (t, tp) for z in (r.numerator, r.denominator) for p in primes_upto(max(z, 2)) if z % p == 0}
    for q in sorted(set(primes_upto(Np)) | extra):
        lhs = sum(F(c, n) * ((vf(q, Np) - vf(q, Np - x)) - (vf(q, N) - vf(q, N - x))) for x, c in hist.items())

        def vq(r):
            return v(q, r.numerator) - v(q, r.denominator) if r else 0
        rhs = N * v(q, N) - Np * v(q, Np) + tp * vq(tp) - t * vq(t)
        out[q] = lhs + rhs
    return out


def setup(N, D, slack=0):
    Np = N + D
    P = primes_upto(Np)
    vt = {q: [vf(q, k + D) - vf(q, k) for k in range(N + 1)] for q in P}
    m = {q: min(vt[q]) - slack for q in P}
    M = {q: max(vt[q]) + slack for q in P}
    cB = {q: vt[q][N] + N * v(q, N) - Np * v(q, Np) for q in P}
    return P, m, M, cB


def exact_ok(N, D, A, b, P, m, M, cB):
    t = F(A, b)
    A2 = A + b * D
    for z in (A, A2):  # a prime above N' would leave an unmatched log q (README, Theorem 2)
        for q in P:
            while z % q == 0:
                z //= q
        if z != 1:
            return False
    return 0 < t < N and all(m[q] <= cB[q] - t * v(q, A) + (t + D) * v(q, A2) - D * v(q, b) <= M[q] for q in P)


def b_choices(P, m, M, cB, D):
    bs = [1]
    for q in P:
        lo, hi = max(1, -((M[q] - cB[q]) // D)), (cB[q] - m[q]) // D
        if hi >= lo:
            bs = bs + [bb * q**e for bb in bs for e in range(lo, hi + 1)]
    return bs


def search(N, D, slack=0, maxnodes=10**8):
    """All (A, b) passing the per-prime ranges of Theorem 2 for the size pair (N, N + D)."""
    P, m, M, cB = setup(N, D, slack)
    lg = {q: log(q) for q in P}
    found, nodes = [], 0
    for b in b_choices(P, m, M, cB, D):
        lb = log(b)
        rest = sorted((q for q in P if b % q), key=lambda q: -abs(cB[q]))
        stack = [(0, 0.0, float(N), 1, 1)]
        while stack:
            i, tl, th, Ap, App = stack.pop()
            nodes += 1
            assert nodes <= maxnodes
            tl = max(tl, Ap / b * (1 - EPS), App / b * (1 - EPS) - D)
            if tl > th:
                continue
            if i == len(rest):
                if App - Ap == b * D and gcd(Ap, b) == 1 and exact_ok(N, D, Ap, b, P, m, M, cB):
                    found.append((Ap, b))
                continue
            if tl > 0:  # largest A, A' still reachable must reach b t, b (t + D)
                UA, UA2 = log(Ap), log(App)
                for q in rest[i:]:
                    c = cB[q]
                    if D % q == 0:
                        UA = UA2 = float('inf')
                        break
                    if c - m[q] > 0:
                        UA += floor((c - m[q]) / tl * (1 + EPS)) * lg[q]
                    if M[q] - c > 0:
                        UA2 += floor((M[q] - c) / (tl + D) * (1 + EPS)) * lg[q]
                if UA < lb + log(tl) - 1e-7 or UA2 < lb + log(tl + D) - 1e-7:
                    continue
            q, c = rest[i], cB[rest[i]]

            def push(lo, hi, a, a2):
                l2, h2 = max(tl, lo - EPS * (1 + abs(lo))), min(th, hi + EPS * (1 + abs(hi)))
                if l2 <= h2:
                    stack.append((i + 1, l2, h2, Ap * q**a, App * q**a2))
            if m[q] <= c <= M[q]:
                stack.append((i + 1, tl, th, Ap, App))
            if M[q] - c > 0:  # q | A' only
                a2 = 1
                while (M[q] - c) / a2 - D >= tl - EPS * (1 + tl) and App * q**a2 <= b * (th + D) * (1 + EPS):
                    push((m[q] - c) / a2 - D, (M[q] - c) / a2 - D, 0, a2)
                    a2 += 1
            if c - m[q] > 0:  # q | A only
                a = 1
                while (c - m[q]) / a >= tl - EPS * (1 + tl) and Ap * q**a <= b * th * (1 + EPS):
                    push((c - M[q]) / a, (c - m[q]) / a, a, 0)
                    a += 1
            if D % q == 0:  # q | A and q | A'
                a = 1
                while Ap * q**a <= b * th * (1 + EPS):
                    a2 = 1
                    while App * q**a2 <= b * (th + D) * (1 + EPS):
                        k, base = a2 - a, c + D * a2
                        if k == 0:
                            if m[q] <= base <= M[q]:
                                push(tl, th, a, a2)
                        else:
                            x1, x2 = (m[q] - base) / k, (M[q] - base) / k
                            push(min(x1, x2), max(x1, x2), a, a2)
                        a2 += 1
                    a += 1
    return found, nodes


def brute(N, D, slack):
    """Same candidates by enumerating every A < bN directly (small N only)."""
    P, m, M, cB = setup(N, D, slack)
    out = []
    for b in b_choices(P, m, M, cB, D):
        for A in range(1, b * N):
            if gcd(A, b) == 1 and exact_ok(N, D, A, b, P, m, M, cB):
                out.append((A, b))
    return sorted(out)


def part1(X, lo=2, hi=None):
    rng = random.Random(77)
    for _ in range(40):  # Theorem 1: the tie difference is sum_q (coefficient) log q
        N = rng.randint(2, 12)
        D = rng.randint(1, 8)
        hist = {x: rng.randint(1, 9) for x in rng.sample(range(N + 1), rng.randint(2, N + 1))}
        vec = tie_vector(hist, N, D)
        diff = log_profile(hist, N + D) - log_profile(hist, N)
        assert abs(sum(float(c) * log(q) for q, c in vec.items()) - diff) < 1e-9
    print('identity: prime expansion of the tie difference agrees on 40 random histograms')
    cand = 0
    for slack in (1, 2):  # validation of the pruned search on relaxed ranges, where candidates exist
        for N in range(2, 13):
            for D in range(1, 9):
                if sum(b * N for b in b_choices(*setup(N, D, slack), D)) > 3 * 10**5:
                    continue
                got = sorted(set(search(N, D, slack)[0]))
                assert got == brute(N, D, slack), (N, D, slack)
                cand += len(got)
    print(f'validation: pruned search equals brute force on relaxed ranges ({cand} relaxed candidates)')
    t0, nodes, pairs = time.time(), 0, 0
    for N in range(lo, hi or X):
        for D in range(1, X - N + 1):
            found, k = search(N, D)
            assert not found, (N, D, found)
            nodes += k
            pairs += 1
    print(f'binomial: no size pair N < N\' <= {X} with {lo} <= N < {hi or X} admits a tie ({pairs} pairs, {nodes} nodes, '
          f'{time.time() - t0:.0f} s)')


# ---------------------------------------------------------------- Part 2: cmb

def part2(Nmax=12, nus=range(-3, 5), R=15):
    try:
        import flint
        flint.ctx.prec = 200

        def ent(w, Z):
            return flint.arb(Z).log() - sum(flint.arb(x) * flint.arb(x).log() for x in w) / Z

        def apart(a, b):
            return not a.overlaps(b)
        how = 'Arb balls'
    except ImportError:
        import mpmath
        mpmath.mp.dps = 60

        def ent(w, Z):
            return mpmath.log(Z) - mpmath.fsum(x * mpmath.log(x) for x in w) / Z

        def apart(a, b):
            return abs(a - b) > mpmath.mpf(10)**-40
        how = 'mpmath (numerical only)'
    laws = {}
    count = 0
    for N in range(2, Nmax + 1):
        C = [comb(N, k) for k in range(N + 1)]
        L = 1
        for c in C:
            L = L * c // gcd(L, c)
        for nu in nus:
            for r in range(1, R + 1):
                for s in range(1, R + 1):
                    if gcd(r, s) != 1:
                        continue
                    base = [C[k] ** nu if nu >= 0 else (L // C[k]) ** (-nu) for k in range(N + 1)]
                    w = [base[k] * r**k * s**(N - k) for k in range(N + 1)]
                    Z = sum(w)
                    laws.setdefault(F(sum(k * x for k, x in enumerate(w)), Z), []).append((N, nu, r, s, w, Z))
                    count += 1
    pairs = 0
    for mean, group in laws.items():
        for i, a in enumerate(group):
            for b in group[i + 1:]:
                if a[0] != b[0]:
                    pairs += 1
                    assert apart(ent(a[4], a[5]), ent(b[4], b[5])), (mean, a[:4], b[:4])
    print(f'cmb: {count} rational laws, {pairs} cross-size pairs with equal mean, entropies all differ ({how})')


if __name__ == '__main__':
    X = int(sys.argv[1]) if len(sys.argv) > 1 else 60
    if len(sys.argv) > 3:  # one chunk of the N range, part 1 only
        part1(X, int(sys.argv[2]), int(sys.argv[3]))
    else:
        part1(X)
        part2()
