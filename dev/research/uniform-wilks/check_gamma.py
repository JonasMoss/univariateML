"""Size of the 3.84 and 5.99 cutoffs for the gamma scale, mean and shape when the shape is tiny (rare.md).

Full two-parameter fits on the log scale, 20000 samples per row. Under two minutes.
"""
import numpy as np
from scipy.special import digamma, gammaln
rng=np.random.default_rng(7)
def root(f,lo,hi):  # f decreasing in log a, vectorized bisection
    for _ in range(80):
        m=(lo+hi)/2; p=f(np.exp(m))>0; lo=np.where(p,m,lo); hi=np.where(p,hi,m)
    return np.exp((lo+hi)/2)
def run(n,lam,R=20000):
    a=lam/n; out=[]
    lx=np.log(rng.gamma(a+1,size=(R,n)))+np.log(rng.random((R,n)))/a
    L=lx.mean(1); mx=lx.max(1); lm=mx+np.log(np.exp(lx-mx[:,None]).mean(1)); xb=np.exp(lm)
    lo=np.full(R,-40.);hi=np.full(R,15.)
    # free: log a - digamma(a) = lm - L ; decreasing in a
    ah=root(lambda a:np.log(a)-digamma(a)-(lm-L),lo,hi)
    l=lambda a,ls:n*((a-1)*L-np.exp(lm-ls)-a*ls-gammaln(a))
    top=l(ah,lm-np.log(ah))
    a0=root(lambda a:L-digamma(a),lo,hi); Ds=2*(top-l(a0,0.))          # scale=1 null
    lmu=np.log(a)                                                      # mean null: scale=mu/a
    am=root(lambda a:np.log(a)+1-digamma(a)+L-lmu-np.exp(lm-lmu),lo,hi); Dm=2*(top-l(am,lmu-np.log(am)))
    sh=ah*0+a; Da=2*(top-l(sh,lm-np.log(a)))
    return [(D>3.8415).mean().round(4) for D in (Ds,Dm,Da)]+[(D>5.9915).mean().round(4) for D in (Ds,Dm,Da)]
print("n lam | size at 3.84: scale mean shape | at 5.99")
for n,lam in [(50,.05),(200,.05),(200,.5),(200,2),(200,10)]: print(n,lam,*map(float,run(n,lam)))
