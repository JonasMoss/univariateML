"""Research-only simulation of exact global profiles, seed 652."""
import csv
from pathlib import Path
import numpy as np
from scipy.stats import poisson
from scipy.special import xlogy
rng = np.random.default_rng(652)
R = 100000
rows = []
for model in ('binom_m3', 'dweibull_beta1'):
    for n in (30, 300, 3000):
        for h in (0., .1, 1., 3., 10.):
            # h is total expected successes for binom, total leakage for Weibull
            if model == 'binom_m3':
                N = 3*n
                p = h/N
                s = rng.binomial(N, p, R)
                est = s/N
                scale = N
                w = scale*est
                var = w*(1-est)
                lr = 2*(xlogy(s, est) + xlogy(N-s, 1-est) -
                        xlogy(s, p) - xlogy(N-s, 1-p))
                zero = (1-p)**N
            else:
                # Sum of n independent geometric failure counts: exact NB law
                q = h/n
                s = rng.negative_binomial(n, 1-q, R)
                est = s/(n+s)
                scale = n
                w = n*est
                var = w*(1-est)**2
                lr = 2*(xlogy(s, est) + xlogy(n, 1-est) -
                        xlogy(s, q) - xlogy(n, 1-q))
                zero = (1-q)**n
            rows.append([model,n,h,R, w.mean(),w.var(),(s==0).mean(),zero,
                         np.exp(-h), ((w-h)**2 <= 1.95996398454**2*var).mean(),
                         (lr<=3.84145882069).mean(),
                         *np.quantile(w,[.05,.5,.95]), *poisson.ppf([.05,.5,.95],h)])
with (Path(__file__).parent/'summary.csv').open('w') as f:
    writer = csv.writer(f)
    writer.writerow('model n h replicates mean variance atom_empirical atom_exact atom_limit wald_coverage lr_coverage q05 q50 q95 pois05 pois50 pois95'.split())
    writer.writerows(rows)
