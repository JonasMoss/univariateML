# Cost scaling of the two stages on near-binomial quantile samples (float64 experiment, not rigorous).
import math, sys
from scipy.stats import binom as B
def sample(Ntrue, p, n):
    xs = [int(B.ppf((i+0.5)/n, Ntrue, p)) for i in range(n)]
    from collections import Counter; c = Counter(xs); v = sorted(c); return v, [c[x] for x in v]
def run(vals, cnts, cap=400000):
    n = sum(cnts); S = sum(a*b for a, b in zip(vals, cnts)); mu = S/n
    var = sum(c*(x-mu)**2 for x, c in zip(vals, cnts))/n; g = mu - var
    if g <= 0: return None
    m = max(vals)
    G = lambda N: n*N*((mu/N) + (1-mu/N)*math.log1p(-mu/N))
    L = lambda N: math.fsum(c*(x*math.log(N) - (math.lgamma(N+1) - math.lgamma(N-x+1))) for x, c in zip(vals, cnts) if x > 0)
    D = lambda N: G(N) - L(N)
    st = lambda N: D(N+1) - D(N)
    lo = hi = m; it = 0
    while st(hi) > 0: lo = hi+1; hi *= 2; it += 1
    while hi > lo:
        mid = lo + (hi-lo)//2; it += 1
        if st(mid) > 0: lo = mid+1
        else: hi = mid
    cand = hi; best = D(cand)
    C = math.ceil(2*S*S/n/best)
    # signed tail: smallest z >= m with -g/2 + max(0,P2-mu^3/3)/z + P3/(z(z-m+1)) < 0
    w = [sum(c for x, c in zip(vals, cnts) if x > j)/n for j in range(m)]
    P2 = sum(wj*j*j for j, wj in enumerate(w)); P3 = sum(wj*j**3 for j, wj in enumerate(w))
    a = max(0.0, P2 - mu**3/3)
    f = lambda z: -g/2 + a/z + P3/(z*(z-m+1))
    lo2, hi2 = m, m
    while f(hi2) >= 0: hi2 *= 2
    while hi2 - lo2 > 1:
        mid = (lo2+hi2)//2
        if f(mid) >= 0: lo2 = mid
        else: hi2 = mid
    T = hi2
    def bnb(high):
        pend = [r for r in [(m, cand-1), (cand+1, high)] if r[0] <= r[1]]; ev = 0; bst = best
        while pend and ev < cap:
            a_, b_ = pend.pop(); ev += 1
            ub = G(a_) - L(b_)
            if ub < bst: continue
            if a_ != b_:
                md = a_ + (b_-a_)//2; pend += [(md+1, b_), (a_, md)]
            elif ub > bst: bst = ub
        return ev if not pend else f'>{cap}'
    return dict(n=n, k=len(vals), m=m, mu=round(mu, 2), g=round(g, 3), Nhat=cand, old=it, C=C, ev_C=bnb(C), T=T, ev_T=bnb(T))
for Ntrue in [50, 200, 1000, 5000, 20000]:
    for p in [0.5, 0.2]:
        r = run(*sample(Ntrue, p, 200))
        print(Ntrue, p, r, flush=True)
