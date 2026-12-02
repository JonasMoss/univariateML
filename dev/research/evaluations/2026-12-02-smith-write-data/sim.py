"""Exact one-free-coordinate likelihoods, numerical monotone score bisection."""
from pathlib import Path
import numpy as np
from scipy.optimize import brentq
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import csv
D=Path(__file__).parent
rng=np.random.default_rng(640)
rows=[]
R=600
def beta_fit(x,a):
    m=x.max()
    # t=1/b; t score = n -(a-1)*sum(tx/(1-tx))
    return 1/brentq(lambda t:len(x)-(a-1)*np.sum(t*x/(1-t*x)),0,np.nextafter(1/m,0),xtol=1e-14)
def tri_fit(x):
    c=.4
    d=x[x>c]-c
    # t=1/(b-c)
    if not len(d): return c
    return c+1/brentq(lambda t:len(x)/(1+c*t)-np.sum(t*d/(1-t*d)),0,np.nextafter(1/d.max(),0),xtol=1e-14)
for fam,a in [('nsbeta',1.5),('nsbeta',2),('nsbeta',3),('triang',2)]:
    for n in [300,3000,30000]:
        rate=n**(1/a) if a<2 else np.sqrt(n*np.log(n)) if a==2 else np.sqrt(n)
        for j in range(R):
            x=1-rng.random(n)**(1/a) if fam=='nsbeta' else rng.triangular(0,.4,1,n)
            b=beta_fit(x,a) if fam=='nsbeta' else tri_fit(x)
            rows.append((fam,a,n,j,(b-1)*rate))
# PPP truncated compensated score; lower endpoint displacement, negate for upper
for M in [100,400]:
    a=1.5;k=a-1
    for j in range(3000):
        y=M*rng.random(rng.poisson(M**a))**(1/a)
        if not len(y): continue
        u=brentq(lambda u:a*M**k-k*np.sum(1/(y-u)),-1e5,np.nextafter(y.min(),-np.inf))
        rows.append(('PPP',a,M,j,-u))
with (D/'errors.csv').open('w') as f:
    w=csv.writer(f);w.writerow(['family','alpha','n_or_cutoff','replicate','scaled_error']);w.writerows(rows)
fig,axs=plt.subplots(2,2,figsize=(10,7))
with (D/'quantiles.csv').open('w') as f:
    w=csv.writer(f);w.writerow(['family','alpha','n_or_cutoff','q05','q25','median','q75','q95'])
    from scipy.stats import norm
    for ax,(fam,a) in zip(axs.flat,[('nsbeta',1.5),('nsbeta',2),('nsbeta',3),('triang',2)]):
        for n in [300,3000,30000]:
            v=np.sort([r[4] for r in rows if r[:3]==(fam,a,n)])
            w.writerow([fam,a,n,*np.quantile(v,[.05,.25,.5,.75,.95])])
            ax.plot(v,np.arange(1,len(v)+1)/len(v),label=str(n))
        if a<2:
            for M in [100,400]:
                v=np.sort([r[4] for r in rows if r[:3]==('PPP',a,M)])
                w.writerow(['PPP',a,M,*np.quantile(v,[.05,.25,.5,.75,.95])])
                ax.plot(v,np.arange(1,len(v)+1)/len(v),'--',label=f'PPP {M}')
        else:
            sd=np.sqrt(.6 if fam=='triang' else 1 if a==2 else (a-2)/a)
            z=np.linspace(-4*sd,4*sd,200); ax.plot(z,norm.cdf(z/sd),'k--',label='limit')
        ax.set(title=f'{fam}, alpha={a}',xlabel='Scaled upper endpoint error',ylabel='CDF');ax.legend()
fig.tight_layout();fig.savefig(D/'cdf.png',dpi=150)
