"""Exact necessary conditions for a joint binomial tie between N and N+1.

For n=t*d, S=t*s, gcd(d,s)=1, put V=d*N-s, W=V+d. Equality requires that
the product of (N+1-x_i) equals ((N/(N+1))^(d*N) * W^W / (d^d*V^V))^t.
We filter all possible rational means strictly between 0 and N for
n <= INT_MAX. The left-hand side is an integer with known bounds on its
prime exponents. No claim is made about separated ties.
"""
from collections import Counter
from itertools import product
import json
import math

LIMIT = 2**31-1


def valuation(n, p):
    exponent = 0
    while n % p == 0:
        n //= p
        exponent += 1
    return exponent


def factor(n):
    factors = {}
    p = 2
    while p*p <= n:
        if n % p == 0:
            k = valuation(n,p)
            factors[p] = k
            n //= p**k
        p += 1
    if n != 1:
        factors[n] = 1
    return factors


def powers(p, bound):
    power = 1
    while power <= bound:
        yield power
        power *= p


def smooth(primes, bound):
    if not primes:
        yield 1
        return
    p, *rest = primes
    for x in powers(p, bound):
        for v in smooth(rest, bound//x):
            yield x*v


def max_exponent(w, p):
    return len(list(powers(p,w)))-1


def denominator_exponents(N, factors):
    # A prime in d cannot divide V or W. If it is in N, its exponent in
    # the integer on the right is exactly d*(N*v_p(N)-v_p(d)).
    return product(*[(0,*range(max(1,N*k-max_exponent(N+1,p)),
                              min(N*k,max_exponent(LIMIT,p))+1))
                    for p,k in factors.items()])


def main():
    stats = Counter()
    successor_candidates, survivors = [], []
    # N>=36 implies N-floor(log2(N+1))>30, so no prime can divide d.
    # d=1 is impossible at any N: W<=N, and the nonnegative exponent
    # at each prime of N+1 would require N+1 to divide W.
    for N in range(1,36):
        nf,wf = factor(N),factor(N+1)
        for exponents in denominator_exponents(N,nf):
            df = {p:k for p,k in zip(nf,exponents) if k}
            d = math.prod(p**k for p,k in df.items())
            if not 1 < d <= LIMIT:
                continue
            stats["size_and_denominator"] += 1
            # A prime of V cannot divide d or W and must be cancelled by
            # the numerator N^(d*N), so it is among the remaining primes of N.
            for V in smooth(list(nf.keys()-df.keys()),d*N-1):
                W = V+d
                stats["size_and_mean"] += 1
                if any(W*valuation(W,p) < d*N*k for p,k in wf.items()):
                    continue
                stats["passes_size_successor"] += 1
                successor_candidates.append((N,d*N-V,d,V,W))
                Vf,Wf = factor(V),factor(W)
                if any(p>N+1 for p in Wf):
                    continue
                e = {p:d*N*(nf.get(p,0)-wf.get(p,0)) - d*df.get(p,0)
                       + W*Wf.get(p,0) - V*Vf.get(p,0)
                     for p in nf.keys() | wf.keys() | df.keys() | Vf.keys() | Wf.keys()}
                if any(not 0 <= k <= d*max_exponent(N+1,p) for p,k in e.items()):
                    continue
                stats["passes_prime_bounds"] += 1
                if sum((p-1)*k for p,k in e.items()) > V:
                    continue
                survivors.append((N,d*N-V,d,e))
    print(json.dumps(dict(counts=stats,successor_candidates=successor_candidates,survivors=survivors),indent=2))


if __name__ == "__main__":
    main()
