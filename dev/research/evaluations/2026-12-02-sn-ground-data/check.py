"""Verify Taylor coefficients with mpmath and summarize bounded likelihood searches."""
import csv
from pathlib import Path
import numpy as np
import mpmath as mp
from scipy.stats import norm, chi2, kstest
from simulate import B,K

mp.mp.dps=60
b=mp.sqrt(2/mp.pi); k=(4-mp.pi)/2; c=1-b*b
j=2*(mp.pi-3); fifth=3*mp.pi**2/4-10*mp.pi+24
for y in map(mp.mpf, ['-3','-1','0','0.7','2']):
    def L(t):
        z=(y+t)/mp.sqrt(1+t*t)
        a=t/mp.sqrt(b*b-c*t*t)
        return -mp.log1p(t*t)/2-(z*z-y*y)/2+mp.log(mp.erfc(-a*z/mp.sqrt(2)))
    coef=mp.taylor(L,0,5)
    expect=[0,0,0,k*(y**3-3*y)/6,j*(y**4-6*y*y+3)/24,
            fifth*(y**5-10*y**3+15*y)/120]
    assert max(abs(u-v) for u,v in zip(coef,expect))<mp.mpf('1e-55')
print("Taylor coefficients checked through order five")
rows=list(csv.DictReader(Path(__file__).with_name('fits.csv').open()))
assert len(rows)==360
print("n finite KS_mu KS_sigma KS_gamma KS_xi KS_omega KS_alpha KS_LR mean_LR reject05 max_dp_cp_alpha max_splits")
for n in (128,1024,8192):
    r=[q for q in rows if int(q['n'])==n]
    ok=[q for q in r if q['status']=='bounded']
    assert len(r)==120
    assert len(ok)==120, [q for q in r if q['status']!='bounded']
    def col(s):return np.array([float(q[s]) for q in ok])
    assert np.max(col('gap_dp_cp'))<=1e-6
    lr=col('lr')
    assert min(lr)>-1e-8
    mu=np.sqrt(n)*col('mu')
    sig=np.sqrt(2*n)*(col('sigma')-1)
    g=np.sqrt(n/6)*col('gamma')
    xi=n**(1/6)*col('xi')
    w=n**(1/3)*(col('omega')-1)
    a=n**(1/6)*col('alpha')
    cdfxi=lambda z:norm.cdf(K*z**3/np.sqrt(6))
    cdfw=lambda z:2*norm.cdf(K*np.maximum(0,2*z)**1.5/np.sqrt(6))-1
    cdfa=lambda z:norm.cdf(K*(B*z)**3/np.sqrt(6))
    ks=[kstest(z,cdf).statistic for z,cdf in zip([mu,sig,g,xi,w,a,lr],[norm.cdf]*3+[cdfxi,cdfw,cdfa,chi2(1).cdf])]
    print(n,len(ok),*[f'{v:.4f}' for v in ks],f'{lr.mean():.4f}',f'{np.mean(lr>chi2.ppf(.95,1)):.4f}',
          f"{np.max(np.abs(col('alpha_dp')-col('alpha_cp'))):.3g}",int(max(col('splits'))))
    print("  centered means",np.mean([mu,sig,g],axis=1),"SD",np.std([mu,sig,g],axis=1,ddof=1))
    print("  centered correlation",np.corrcoef([mu,sig,g])[np.triu_indices(3,1)])
