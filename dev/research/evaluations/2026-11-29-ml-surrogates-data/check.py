# k=1 trimmed (top-1 deleted) log-likelihood for a 2-component normal mixture
# on single-normal data: compare the degenerate spike limit with the best
# regular fit (sigma_j >= 0.02).
import numpy as np
from scipy.optimize import minimize
from scipy.stats import norm
from scipy.special import logsumexp

def trimmed(theta, x, k=1):
    a, m1, ls1, m2, ls2 = theta
    w = 1/(1+np.exp(-a))
    s1, s2 = np.exp(ls1), np.exp(ls2)
    if s1 < 0.02 or s2 < 0.02: return -np.inf
    lf = logsumexp([np.log(w)+norm.logpdf(x,m1,s1), np.log1p(-w)+norm.logpdf(x,m2,s2)], axis=0)
    return np.sort(lf)[:len(x)-k].sum()

def normal_ll(x):
    return norm.logpdf(x, x.mean(), x.std()).sum()

rng = np.random.default_rng(1)
for n in (50, 200):
    wins = 0; gaps = []
    for rep in range(10):
        x = rng.standard_normal(n)
        degen = max(normal_ll(np.delete(x, i)) for i in range(n))
        best = -np.inf
        for s in range(8):
            t0 = [rng.normal(), rng.choice(x), np.log(rng.uniform(.3,1.5)), rng.choice(x), np.log(rng.uniform(.3,1.5))]
            r = minimize(lambda t: -trimmed(t, x) if np.isfinite(trimmed(t,x)) else 1e10, t0, method="Nelder-Mead", options=dict(maxiter=1500, xatol=1e-8, fatol=1e-10))
            best = max(best, -r.fun)
        gaps.append(degen - best); wins += degen > best
    print(flush=True); print(f"n={n}: degenerate beats best regular fit in {wins}/10; median gap {np.median(gaps):.2f}, log n = {np.log(n):.2f}")
