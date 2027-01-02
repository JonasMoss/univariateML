"""Interval version of the grid checks in check_gamma_finite.py, for Lemma 1 of gamma-finite.md.

Written independently of that script, by its referee. Every operation is rounded outwards. The only assumption
is that log, exp, expm1 and log1p of numpy are within 8 units in the last place.
Arguments: values of n, default all of 2..59. All of them take about 30 core minutes; the cases n >= 60 always run.
"""
import math
import os
import sys
from fractions import Fraction as Q
from multiprocessing import Pool

for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np


# ---------- intervals, and enclosures of k, m, mu, N, q ----------
dn=lambda x:np.nextafter(x,-np.inf); up=lambda x:np.nextafter(x,np.inf)
def wid(x,s): # library functions: allow 8 ulp
    return x+s*np.abs(x)*2.0**-49+s*5e-320
class I:
    def __init__(s,lo,hi=None):
        s.lo=np.asarray(lo,float); s.hi=s.lo if hi is None else np.asarray(hi,float)
    def __add__(s,o): o=c(o); return I(dn(s.lo+o.lo),up(s.hi+o.hi))
    __radd__=__add__
    def __neg__(s): return I(-s.hi,-s.lo)
    def __sub__(s,o): return s+(-c(o))
    def __rsub__(s,o): return c(o)+(-s)
    def __mul__(s,o):
        o=c(o); P=[s.lo*o.lo,s.lo*o.hi,s.hi*o.lo,s.hi*o.hi]
        return I(dn(np.minimum(np.minimum(P[0],P[1]),np.minimum(P[2],P[3]))),up(np.maximum(np.maximum(P[0],P[1]),np.maximum(P[2],P[3]))))
    __rmul__=__mul__
    def inv(s):
        assert np.all((s.lo>0)|(s.hi<0)); return I(dn(1/s.hi),up(1/s.lo))
    def __truediv__(s,o): return s*c(o).inv()
    def __rtruediv__(s,o): return c(o)*s.inv()
    def __getitem__(s,i): return I(s.lo[i],s.hi[i])
    def width(s): return (s.hi-s.lo).max()
def c(x): return x if isinstance(x,I) else I(x)
def log(x): return I(wid(np.log(x.lo),-1),wid(np.log(x.hi),1))
def exp(x): return I(wid(np.exp(x.lo),-1),wid(np.exp(x.hi),1))
def em1(x): return I(wid(np.expm1(x.lo),-1),wid(np.expm1(x.hi),1))
def l1p(x): return I(wid(np.log1p(x.lo),-1),wid(np.log1p(x.hi),1))
def fr(a,b): return I(float(a))/float(b)
B=[(1,6),(-1,30),(1,42),(-1,30),(5,66),(-691,2730),(7,6),(-3617,510)]
def alt(x,terms):
    """sum of enveloping series in 1/x; the last term is the remainder bound"""
    S=I(np.zeros_like(x.lo)); xi=x.inv()
    def pw(k):
        r=xi
        for _ in range(k-1): r=r*xi
        return r
    for co,k in terms[:-1]: S=S+co*pw(k)
    co,k=terms[-1]; r=co*pw(k)
    return S+I(np.minimum(r.lo,0),np.maximum(r.hi,0))
Tk=[(fr(1,2),1)]+[(fr(b,d*2*(j+1)),2*(j+1)) for j,(b,d) in enumerate(B)]                # log x - psi
T1=[(fr(1,2),2)]+[(fr(b,d),2*(j+1)+1) for j,(b,d) in enumerate(B)]                     # psi' - 1/x
T2=[(fr(1,1),3)]+[(fr(b*(2*(j+1)+1),d),2*(j+1)+2) for j,(b,d) in enumerate(B)]         # -psi'' - 1/x^2
TG=[(fr(b,d*2*(j+1)*(2*(j+1)-1)),2*(j+1)-1) for j,(b,d) in enumerate(B)]               # lnGamma - stirling
R=16
def _shift(f_big,f_small):
    def g(a):
        big=a.lo>=R
        A=I(np.where(big,a.lo,R),np.where(big,a.hi,R+1.)); C=I(np.where(big,1.,a.lo),np.where(big,1.,a.hi))
        x,y=f_big(A),f_small(C); return I(np.where(big,x.lo,y.lo),np.where(big,x.hi,y.hi))
    return g
def _ksmall(a):
    S=I(np.zeros_like(a.lo))
    for j in range(R-1,-1,-1): S=S+(a+float(j)).inv()
    return S+alt(a+float(R),Tk)-log((a+float(R))/a)
_k=_shift(lambda a:alt(a,Tk),_ksmall)
def _mono(f,sgn):
    def g(a): # monotone function: evaluate endpoints
        a=c(a); l,h=f(I(a.lo)),f(I(a.hi))
        return I(l.lo,h.hi) if sgn>0 else I(h.lo,l.hi)
    return g
k=_mono(_k,-1)
def _psi1(a):
    S=I(np.zeros_like(a.lo))
    for j in range(R-1,-1,-1): z=(a+float(j)).inv(); S=S+z*z
    x=a+float(R); return S+x.inv()+alt(x,T1)
def _msmall(a): return a*a*_psi1(a)-a
m=_mono(_shift(lambda a:a*a*alt(a,T1),_msmall),-1)
def mu(a): # -(2a^2 psi1 + a^3 psi2 - a), point input; use recurrence pieces to avoid 1/a cancellation: 2a^2psi1=2+2a^2psi1(a+1), a^3psi2=-2+a^3psi2(a+1)
    S1=I(np.zeros_like(a.lo));S2=S1
    for j in range(R-1,0,-1): z=(a+float(j)).inv(); S1=S1+z*z; S2=S2+2.0*z*z*z
    x=a+float(R); S1=S1+x.inv()+alt(x,T1); S2=S2+x.inv()*x.inv()+alt(x,T2)
    return a+a*a*a*S2-2.0*a*a*S1
L2P=log(I(2*np.pi*(1-1e-16),2*np.pi*(1+1e-16)))*.5
def _lgst(x): return (x-.5)*log(x)-x+L2P+alt(x,TG)
def _Nbig(x): # x psi - x - lnG = log(x)/2 - .5... with psi=log x - ks
    return .5*log(x)-L2P-x*alt(x,Tk)-alt(x,TG)
def _Nsmall(a):
    S=I(np.zeros_like(a.lo))
    for j in range(R): S=S+log(a+float(j))
    return a*(log(a)-_ksmall(a))-a-(_lgst(a+float(R))-S)
N=_mono(_shift(_Nbig,_Nsmall),1)
QT=[(fr(b,d*math.factorial(2*(j+1))),2*(j+1)-1) for j,(b,d) in enumerate(B)]
def _q(t):
    sm=t.lo<.5; A=I(np.where(sm,t.lo,.1),np.where(sm,t.hi,.1)); C=I(np.where(sm,1.,t.lo),np.where(sm,1.,t.hi))
    S=I(np.full_like(A.lo,.5))
    A2=A*A; p=A
    for i,(co,_) in enumerate(QT):
        r=co*p
        S=S+(r if i<len(QT)-1 else I(np.minimum(r.lo,0)*2,np.maximum(r.hi,0)*2)); p=p*A2
    y=-1.0/em1(-C)-C.inv()
    return I(np.where(sm,S.lo,y.lo),np.where(sm,S.hi,y.hi))
q=_mono(_q,1)
def enclosures():
    """The enclosures contain 40-digit values from mpmath."""
    import mpmath as mp; mp.mp.dps=40
    def M(f,F,xs):
        v=f(I(np.array(xs))); w=0
        for x,l,h in zip(xs,v.lo,v.hi):
            t=F(mp.mpf(x)); assert mp.mpf(l)<=t<=mp.mpf(h),(x,l,h,t); w=max(w,float((mp.mpf(h)-l)/abs(t)))
        print("ok rel width",w)
    xs=list(np.exp(np.linspace(np.log(1e-6),np.log(5e4),300)))+[15.999,16.,16.5,1.]
    M(k,lambda a:mp.log(a)-mp.psi(0,a),xs); M(m,lambda a:a*a*mp.psi(1,a)-a,xs)
    M(mu,lambda a:-(2*a*a*mp.psi(1,a)+a**3*mp.psi(2,a)-a),[x for x in xs if x<50])
    M(N,lambda a:a*mp.psi(0,a)-a-mp.loggamma(a),xs)
    M(q,lambda t:1/(1-mp.exp(-t))-1/t,xs+[.499,.5,.501])


# ---------- (S) and the comparison function for n >= 60, and (L) ----------
def sbox():
    P=np.linspace(.5-1e-12,1/1.3+1e-12,3001); V=np.linspace(0,1/60+1e-15,201); s=I(.14-1e-17*4,.14+4e-17); w0=9
    p0,p1=I(P[:-1]),I(P[1:]); kh=lambda p:k(p.inv())
    kp=kh(p0)
    for v0,v1 in zip(V[:-1],V[1:]):
        v0,v1=I(v0),I(v1); sig=(1.-v1*v1)/(3.*(1.+3.*v1)); w=kp-kh(v1*p0)
        La=(1.-v0)*p1*p1/(6.*w*(1.+sig*p0/(1.+s*p0)))
        sl=(1.-La)/(1.-v0*La)*m((p0*(1.-v1)).inv())-.5-v1*p1/12.
        w0=min(w0,sl.lo.min())
    return w0
def knee():
    a=np.linspace(1.3-1e-12,2,20001); s=I(.14-4e-17,.14+4e-17); A,Bb=I(a[:-1]),I(a[1:])
    return (m(Bb)-.5-(1.+s/3600./A)/(6.*(A+s))).lo.min()
def theta(n):
    cc=(n-1)/2; t=np.linspace(.001,1,100001); 
    Y=-(l1p(-I(t[1:-1]))+I(t[1:-1]))*cc
    num=-em1(-Y); best=(num/(cc*I(t[:-2])*(cc*I(t[:-2])))).hi.max()
    t0=I(.001); best=max(best,(-(l1p(-t0)+t0)/(t0*t0)/cc).hi.max(),(1./(cc*I(t[-2])*(cc*I(t[-2])))).hi.max())
    return float(best)
def L(n,top):
    """largest a_L (rigorous)"""
    T=theta(n); a0=np.exp(-.5772156649015329-2*T-1/(n-1))/n*.999
    a=np.exp(np.linspace(np.log(a0),np.log(top),int(np.log(top/a0)/4e-4)+2)); a[-1]=max(a[-1],top)
    lo,hi=I(a[:-1]),I(a[1:]); r=hi/lo; s=float(n)/I(float(n-1))
    left=float(n)*T*mu(lo)*r*r*m(lo); x=s*hi; b=float(n)*lo
    right=x*k(x)*(m(x)-b*k(b))
    rel=1-left.hi/right.lo
    bad=np.flatnonzero(left.hi>=right.lo)
    return T,a0,(a[bad[0]] if len(bad) else a[-1]),rel[:bad[0] if len(bad) else None].min()

# ---------- the middle range for one n ----------
_N=_shift(_Nbig,_Nsmall)
def mid(n,aL):
    wn=float(Q(2,9*(n+3))/(Q(1,27)+Q(n**4,15*(n*n-1)*(n+3)*(n+5))))*(1-1e-12); f=float(n)
    Wf=lambda a:_k(I(a))-_k(f*I(a))
    lo,hi=aL,1e5
    for _ in range(100):
        md=(lo*hi)**.5
        if Wf(np.array([md])).lo[0]>wn*.999: lo=md
        else: hi=md
    st=lambda w:min(.1*w*w,.02,.3/w)/(n-1)
    wL=Wf(np.array([aL])).hi[0]; J=60; Eg=20*np.linspace(0,1,J+1)**3
    d=min(st(wn)/2,1e-4,st(wL)/2); end=int(np.log(hi/aL)/d)+1; size=end+int((Eg[-1]/((n-1)/2)+.1)/d)+3
    a=aL*np.exp(d*np.arange(size)); a[0]=aL; assert np.all(np.diff(a)>0)
    Wl,Wh,Pl,Ph=[],[],[],[]
    for b in range(0,size,100000):
        A=a[b:b+100000]; w=Wf(A); p=_N(f*I(A))-f*_N(I(A))
        Wl.append(w.lo);Wh.append(w.hi);Pl.append(p.lo);Ph.append(p.hi)
    Wl,Wh,Pl,Ph=map(np.concatenate,(Wl,Wh,Pl,Ph))
    idx=[0];i=0
    while i<end: i+=max(1,int(st(Wl[i])/d)); idx.append(i)
    idx=np.array(idx); HL=[]; b=0
    while b<len(idx):
        K=idx[b:b+3000]; K=K[(K-K[0])*d<.05]; i0=K[0]
        off=np.unique(np.searchsorted(Ph[i0]-Pl[i0:],Eg)); off=off[(off>0)&(off+K[-1]<size)]
        M=K[:,None]+off[None]
        xl=np.maximum(dn(Wl[K][:,None]-Wh[M]),0); eh=up(Ph[K][:,None]-Pl[M])
        r=f*_q(f*I(xl))-_q(I(xl))
        z=np.zeros((len(K),1))
        fl=np.maximum.accumulate(np.concatenate([z+(n-1)/2,r.lo],1),1)
        eh=np.maximum.accumulate(np.concatenate([z,eh],1),1)
        de=I(eh[:,1:])-I(eh[:,:-1]); assert de.lo.min()>0
        # lower bound of chord slope * int e^-e ; df>=0
        t=(I(fl[:,1:])-I(fl[:,:-1])); t=I(np.maximum(t.lo,0),np.maximum(t.hi,0))*(exp(-I(eh[:,:-1]))*(-em1(-de))/de)
        H=(fl[:,0]+t.lo.sum(1)*(1-1e-13))*(1-1e-15)
        HL.append((I(H)/I(Wh[K])).lo); b+=len(K)
    hl=np.concatenate(HL); al=(I(hl)/float(n-1)).lo
    wl=Wl[idx]; sl=1-_k(I(al[:-1])).hi/wl[1:]
    assert Wh[idx[-1]]<wn and np.all(np.diff(idx)>0) and idx[-1]>=end
    return wn,wL,len(idx),sl.min()

def one(n):
    _, _, aL, rel = L(n, 1.3)
    wn, wL, points, slack = mid(n, float(aL))
    return n, aL, rel, points, slack


if __name__ == "__main__":
    enclosures()
    print(f"(S) least slack {sbox():.2e}; comparison function {knee():.2e}; (L) at n=60 {L(60, 1.3000001)[3]:.1e}", flush=True)
    ns = [int(x) for x in sys.argv[1:]] or range(59, 1, -1)
    worst = [np.inf, np.inf]
    with Pool(4) as pool:
        for n, aL, rel, points, slack in pool.imap_unordered(one, ns, 1):
            assert rel > 0 and slack > 0
            worst = [min(worst[0], rel), min(worst[1], slack)]
            print(f"n={n} a_L={aL:.4f} (L) {rel:.1e}, middle {slack:.2e} on {points} points", flush=True)
    print(f"all pass; least relative slack (L) {worst[0]:.1e}, middle {worst[1]:.2e}")
