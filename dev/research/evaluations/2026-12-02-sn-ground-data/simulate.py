"""Independent shape-coordinate profile searches with conditional gap bounds."""
import csv
import heapq
from pathlib import Path
import numpy as np
from scipy.special import log_ndtr
from scipy.optimize import minimize_scalar, brentq
from scipy.stats import norm, chi2, kstest

B = np.sqrt(2 / np.pi)
K = (4 - np.pi) / 2
C = 1 - B*B
GMAX = K*(B/np.sqrt(C))**3
LOG2 = np.log(2)
GAP = .005  # total log-likelihood, not per observation

def gamma(a):
    return K*(B*a/np.sqrt(1+C*a*a))**3

def alpha(g):
    t = np.cbrt(g/K)
    return t/np.sqrt(B*B-C*t*t)

def fit(x):
    n = len(x)
    m,s = x.mean(),x.std()
    y = (x-m)/s
    cache = {}
    def obj(a,e,h):
        z=e*y-h
        u=a*z
        l=log_ndtr(u)
        r=np.exp(-u*u/2-np.log(2*np.pi)/2-l)
        return np.log(e)+np.mean(-z*z/2+l+LOG2),z,r
    def profile(a):
        if a in cache: return cache[a][0]
        _,e,h,*_ = cache[min(cache,key=lambda q:abs(a-q))] if cache else (-.5,1.,0.)
        for _ in range(100):
            v,z,r=obj(a,e,h)
            w=1+a*a*r*(a*z+r)
            slope=-z+a*r
            score=np.array([1/e+np.mean(y*slope),-slope.mean()])
            if np.max(np.abs(score))<3e-9:
                const=np.mean(log_ndtr(a*z)-r*a*z)+LOG2
                cache[a]=(v,e,h,const,np.mean(r*y),r.mean())
                return v
            cross=-np.mean(y*w)
            step=np.linalg.solve([[1/e**2+np.mean(y*y*w),cross],[cross,w.mean()]],score)
            for j in range(45):
                ee,hh=np.array([e,h])+step*2.**(-j)
                if ee>0 and obj(a,ee,hh)[0]>=v-2e-15:
                    e,h=ee,hh
                    break
            else: break
        raise RuntimeError("inner solver")
    def tail(A,yy):
        def grad(c):
            d=c-yy
            return np.mean(d*(1+A*A*(d>0)))
        c=brentq(grad,yy.min(),yy.max())
        q=np.mean((yy-c)**2*(1+A*A*(yy<c)))
        return LOG2-.5-.5*np.log(q)
    A=4.
    while A<128 and max(tail(A,y),tail(A,-y))>-.5-GAP/n:
        A*=2
    if max(tail(A,y),tail(A,-y))>-.5-GAP/n:
        raise RuntimeError("tail not excluded")
    grid=np.r_[-np.geomspace(A,.025,25),0.,np.geomspace(.025,A,25)]
    def search(cp):
        g=gamma(grid) if cp else grid
        inv=alpha if cp else lambda a:a
        values=[profile(inv(a)) for a in g]
        candidates=[(v,inv(a)) for v,a in zip(values,g)]
        for j in range(1,len(g)-1):
            if values[j]>=max(values[j-1],values[j+1]):
                r=minimize_scalar(lambda a:-profile(inv(a)),bounds=(g[j-1],g[j+1]),
                                  method="bounded",options={"xatol":1e-10})
                if not r.success: raise RuntimeError("outer solver")
                candidates.append((-r.fun,inv(r.x)))
        return max(candidates)
    d,ac=search(False),search(True)
    if abs(d[0]-ac[0])*n>1e-6: raise RuntimeError("coordinate disagreement")
    best,a=max(d,ac)
    # Tangent upper bound, convex in shape after maximizing over nuisance.
    def ub(l,r):
        mid=(l+r)/2
        v=profile(mid)
        _,e,h,const,q,p=cache[mid]
        def end(a):
            ee=(a*q+np.hypot(a*q,2))/2
            hh=-a*p
            return const+np.log(ee)-(ee*ee+hh*hh)/2+a*(ee*q-hh*p)
        return max(end(l),end(r))+2e-12
    heap=[]
    def push(l,r):
        u=ub(l,r)
        if u>best+GAP/n: heapq.heappush(heap,(-u,l,r))
    for l,r in zip(grid[:-1],grid[1:]): push(l,r)
    count=0
    while heap:
        u,l,r=heapq.heappop(heap)
        if -u<=best+GAP/n: break
        if count>=100000: raise RuntimeError("certificate budget")
        mid=(l+r)/2
        push(l,mid);push(mid,r)
        count+=1
    if max(v[0] for v in cache.values())>best+1e-6/n:
        raise RuntimeError("missed profile maximum")
    v,e,h,*_=cache[a]
    w=s/e
    xi=m+w*h
    delta=a/np.hypot(1,a)
    mu=xi+w*B*delta
    sigma=w*np.sqrt(1-B*B*delta*delta)
    return [xi,w,a,mu,sigma,gamma(a),2*n*(v+.5),d[1],ac[1],n*abs(d[0]-ac[0]),count]

def main():
    rng=np.random.default_rng(637)
    with Path(__file__).with_name("fits.csv").open("w",newline="") as f:
        wr=csv.writer(f)
        wr.writerow("n rep status xi omega alpha mu sigma gamma lr alpha_dp alpha_cp gap_dp_cp splits".split())
        for n in (128,1024,8192):
            for i in range(120):
                x=rng.standard_normal(n)
                try: wr.writerow([n,i,"bounded",*fit(x)])
                except RuntimeError as e: wr.writerow([n,i,str(e)])
            f.flush()
            print("finished",n,flush=True)

if __name__=="__main__": main()
