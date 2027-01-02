"""Checks for knee-cutoffs.md: the constants, the explicit bound, the inequalities behind the
modulus and the certified maximization, and a small simulation. Under a minute on four cores.
--estimate reproduces the table of estimates (about six core minutes). Needs gcc.
"""
import ctypes
import subprocess
import sys
import tempfile
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, minimize_scalar
from scipy.special import expit, log_ndtr
from scipy.stats import poisson

FAMILIES = ("transformed gamma", "Burr", "ex-Gaussian")
KAPPA = (np.euler_gamma, 0.0, 0.0)
LEFT = (-6.0, -45.0, -25.0)

# Simulation of the limit in units where the null intensity far out is 1 and the true width is mu.
# Every maximum is bracketed by Lemma 3 of the note, up to rounding and terms below 1e-9.
C_CODE = r"""
#include <math.h>
#include <stdint.h>
#define EPS 0.2
#define MAXN 200000
typedef uint64_t u64;
static const double KAP[3]={0.57721566490153286,0,0};
static const double MARGIN[3]={0.1996,0.4427,0.2481};  /* min_y {y+(1-EPS)R(y)} - kappa, rounded down */
static const double WMIN[3]={1.52620511159586,1.0,1.7959};  /* widths in (0,WMIN) lose to the wall */
static const double YCUT[3]={23,23,6.6};
typedef struct {u64 s[4]; double U[MAXN]; double b[1024]; int nb; int n; double T,a,mu; int fam; } St;
static inline u64 rotl(u64 x,int k){return (x<<k)|(x>>(64-k));}
static inline u64 nxt(u64*s){u64 r=rotl(s[0]+s[3],23)+s[0],t=s[1]<<17;s[2]^=s[0];s[3]^=s[1];s[1]^=s[2];s[0]^=s[3];s[2]^=t;s[3]=rotl(s[3],45);return r;}
static inline double un(St*q){return ((nxt(q->s)>>11)+0.5)*0x1p-53;}
static double ex(St*q){ if(q->nb==0){for(int i=0;i<1024;i++)q->b[i]=un(q);for(int i=0;i<1024;i++)q->b[i]=-log(q->b[i]);q->nb=1024;} return q->b[--q->nb];}
static inline double rr(int f,double y){
  if(f==0) return exp(-y);
  if(f==1) return y>-30?log1p(exp(-y)):-y;
  return y>-25? -log(0.5*erfc(-y*M_SQRT1_2)) : 0.5*y*y+log(-y)+0.91893853320467274-log1p(-1/(y*y)+3/(y*y*y*y));}
static void grow(St*q,double T){ /* extend the process to (.,T] */
  double t=q->T,lim=40*q->mu;int n=q->n;
  if(t==0&&q->mu>0){ double s=ex(q);int m=0; while(s<q->mu){double y=-ex(q);if(un(q)<exp(-rr(q->fam,y)-y)){double v=q->mu*y;int i=m++;while(i>0&&q->U[i-1]>v){q->U[i]=q->U[i-1];i--;}q->U[i]=v;} s+=ex(q);} n=m;}
  double a=q->a;
  for(;;){double u=t+ex(q); if(u>T)break; t=u;
    if(u<lim&&un(q)>=exp(-rr(q->fam,u/q->mu)))continue;
    double z=(1-EPS)*u-n; if(z>a)a=z; if(n<MAXN)q->U[n++]=u;}
  double z=(1-EPS)*T-n; if(z>a)a=z; q->a=a;q->T=T;q->n=n;}
static inline int upto(St*q,double x){int lo=0,hi=q->n;while(lo<hi){int m=(lo+hi)>>1;if(q->U[m]<x)lo=m+1;else hi=m;}return lo;}
/* sums of r, -r', r'', U(-r') at y=cU-b */
static void sums(St*q,double c,double b,double*A,double*B,double*C,double*D){
  const double*U=q->U;int f=q->fam,n=upto(q,(b+YCUT[f])/c),i=0;double s0=0,s1=0,s2=0,s3=0;
  if(f==0){for(i=0;i<n;i++){double e=exp(b-c*U[i]);s0+=e;s3+=U[i]*e;} s1=s2=s0;}
  else if(f==1){for(;i<n&&c*U[i]-b<-30;i++){s0+=b-c*U[i];s1+=1;s3+=U[i];}
    for(;i<n;i++){double e=exp(b-c*U[i]),d=e/(1+e);s0+=log1p(e);s1+=d;s2+=d*(1-d);s3+=U[i]*d;}}
  else {for(;i<n&&c*U[i]-b<-25;i++){double y=c*U[i]-b;s0+=rr(2,y);double d=-y-1/y+2/(y*y*y);s1+=d;s2+=1;s3+=U[i]*d;}
    for(;i<n;i++){double y=c*U[i]-b,P=0.5*erfc(-y*M_SQRT1_2),d=0.3989422804014327*exp(-0.5*y*y)/P;s0-=log(P);s1+=d;s2+=d*(y+d);s3+=U[i]*d;}}
  *A=s0;*B=s1;*C=s2;*D=s3;}
/* G(W,b)=W(b+kappa)-sum r ; returns G, slope of -sum r in c */
static double at(St*q,double W,double b,double*Kc){double A,B,C,D;sums(q,1/W,b,&A,&B,&C,&D);*Kc=D;return W*(b+KAP[q->fam])-A;}
/* sup over b; *b holds a start */
static double prof(St*q,double W,double*b,double*Kc){
  double c=1/W,u1=q->U[0];
  if(q->fam==0){int n=upto(q,u1+YCUT[0]*W);double S=0,S1=0;const double*U=q->U;
    for(int i=0;i<n;i++){double e=exp(c*(u1-U[i]));S+=e;S1+=U[i]*e;}
    *b=log(W/S)+c*u1;*Kc=W*S1/S;return W*(*b+KAP[0])-W;}
  double x=*b,lo=-1e300,hi=1e300,A,B,C,D;
  for(int k=0;k<100;k++){sums(q,c,x,&A,&B,&C,&D);double g=W-B; if(g>0)lo=x;else hi=x;
    if(fabs(g)<1e-9*W||hi-lo<1e-13)break;
    double st=C>1e-12?g/C:(g>0?1:-1); if(st>2)st=2;if(st<-2)st=-2; double y=x+st; if(y<=lo||y>=hi)y=0.5*(lo+hi); x=y;}
  *b=x;*Kc=D;return W*(x+KAP[q->fam])-A;}
typedef struct {double W,v,K,b;} Kn;
/* certified bracket of max over the knots' range; best on entry = value known to be attained */
static void refine(St*q,Kn*k,int m,int null,double tol,double*best,double*ub){
  double B=*best;for(int i=0;i<m;i++)if(k[i].v>B)B=k[i].v;
  double top=B; static __thread Kn st[400]; 
  for(int i=0;i+1<m;i++){ int s=0; st[s++]=k[i+1]; Kn L=k[i];
    while(s){Kn H=st[s-1];double d=log(H.W/L.W);double g=H.K/H.W-L.K/L.W; /* H wider */
      double u=fmax(L.v,H.v)+(g>0?tanh(d/4)*g:0);
      if(u<=B+tol||s>390||d<1e-7){ if(u>top)top=u; L=H;s--; continue;}
      Kn M;M.W=sqrt(L.W*H.W); M.b=null?0:0.5*(L.b*L.W+H.b*H.W)/M.W; M.v=null?at(q,M.W,0,&M.K):prof(q,M.W,&M.b,&M.K); if(M.v>B)B=M.v; st[s++]=M;}}
  if(B>top)top=B; *best=B;*ub=top;}
static __thread St qq;
long last(double*x,long m){long n=qq.n<m?qq.n:m;for(long i=0;i<n;i++)x[i]=qq.U[i];return n;}
/* per sample: lower and upper value of D for scale, width, both */
void knee(int fam,double mu,long N,u64 seed,double*out){
  St*q=&qq;u64 z=seed;const double tol=0.002;
  for(int i=0;i<4;i++){z+=0x9e3779b97f4a7c15ULL;u64 x=z;x=(x^(x>>30))*0xbf58476d1ce4e5b9ULL;x=(x^(x>>27))*0x94d049bb133111ebULL;q->s[i]=x^(x>>31);}
  q->nb=0;q->fam=fam;q->mu=mu;double kap=KAP[fam],f=exp(0.25);
  static __thread Kn k[4000],r[4000];
  for(long s=0;s<N;s++){ q->n=0;q->T=0;q->a=0; double K,b0,Wm,Wn,T=150+(fam==2?8:25)*mu;
    for(int g=0;g<200;g++){ grow(q,T); b0=q->U[0]>0?0:-1e300;
      for(int i=0;i<4;i++){double v=at(q,(mu>1?mu:1)*(0.6+0.6*i),0,&K);if(v>b0)b0=v;}
      Wm=fmax((q->a/(1-EPS)-q->U[0])/MARGIN[fam],WMIN[fam]); Wn=fmax((q->a/(1-EPS)-b0)/MARGIN[fam],Wm);
      double need=1.02*YCUT[fam]*Wn+10; if(q->n-(1-EPS)*T+q->a<35&&need<T+40)need=T+40;
      if(need<=T)break; T=need*1.05;}
    double u1=q->U[0],M=u1,Mu,Nu,N0=u1>0?0:-1e300,cap; int m=0;
    for(double W=WMIN[fam];;W*=f){ if(W>Wm)W=Wm; k[m].W=W; k[m].b=m?k[m-1].b*k[m-1].W/W:u1/W; k[m].v=prof(q,W,&k[m].b,&k[m].K); m++; if(W>=Wm)break;}
    refine(q,k,m,0,tol,&M,&Mu);
    m=0; for(double W=Wn;;W/=f){ r[m].W=W;r[m].b=0;r[m].v=at(q,W,0,&r[m].K); if(r[m].v>N0)N0=r[m].v; m++;
      if(u1>0){ if(kap*W<=0.25*tol){cap=kap*W;break;} } else if(r[m-1].K<=0){cap=r[m-1].v;break;}  /* concave in 1/W */
      if(m>3990){cap=1e300;break;} }
    for(int i=0;i<m/2;i++){Kn t=r[i];r[i]=r[m-1-i];r[m-1-i]=t;}
    refine(q,r,m,1,tol,&N0,&Nu); if(cap>Nu)Nu=cap;
    double b=mu>0?u1/mu:0,w=mu>0?prof(q,mu,&b,&K):u1,j=mu>0?at(q,mu,0,&K):0,*o=out+6*s;
    o[0]=2*(M-Nu);o[1]=2*(Mu-N0);o[2]=2*(M-w);o[3]=2*(Mu-w);o[4]=2*(M-j);o[5]=2*(Mu-j);}}
"""


def r(f, y):
    if f == 0:
        return np.exp(-np.maximum(y, -700))
    return np.logaddexp(0, -y) if f == 1 else -log_ndtr(y)


def d(f, y):
    """-r'(y)"""
    if f == 0:
        return np.exp(-np.maximum(y, -700))
    return expit(-y) if f == 1 else np.exp(-y * y / 2 - log_ndtr(y)) / np.sqrt(2 * np.pi)


def dd(f, y):
    """r''(y)"""
    return (np.exp(-y), expit(y) * expit(-y), d(2, y) * (y + d(2, y)))[f]


def q(f, w):
    """max over y of kappa w - w y - r(y)"""
    if f == 0:
        return KAPPA[0] * w + w * np.log(w) - w
    return -minimize_scalar(lambda y: w * y + r(f, y), bounds=(-w - 5, 9), method="bounded", options={"xatol": 1e-11}).fun


TABLE = np.linspace(-60, 8, 68001)
SLOPE = d(2, TABLE)


def dq(f, w):
    return KAPPA[0] + np.log(w) if f == 0 else -np.interp(-w, -SLOPE, TABLE)


def constants(f):
    def total(g, a, b=45.0):
        k = np.linspace(a, b, 40)
        return sum(quad(g, x, y, epsabs=1e-12)[0] for x, y in zip(k[:-1], k[1:]))

    h = lambda y: np.exp(-r(f, y))
    a = LEFT[f]
    j = total(lambda y: (y * d(f, y)) ** 2 * h(y), a)
    j2 = total(lambda y: (y * y * (d(f, y) ** 2 - dd(f, y)) + 2 * y * d(f, y)) ** 2 * h(y), a)
    k = total(h, a, 0) + total(lambda y: 1 - h(y), 0)
    k1 = total(lambda y: r(f, y) * h(y), a)
    w0 = (np.exp(1 - np.euler_gamma), 1.0, None)[f] or brentq(lambda w: q(2, w), 1.5, 2)
    return j, j2, k, k1, w0


def explicit(job):
    """A(lam) of Theorem (explicit tail), by quadrature on fixed grids."""
    f, mu, nw, ns, nu = job
    lams, kap = np.array([0.75, 0.8, 0.85, 0.9, 0.93]), KAPPA[f]
    base = np.sinh(np.linspace(-1, 1, nu) * 7) / np.sinh(7) * (30 if f == 2 else 45)

    def inner(w, rho):
        scale, z = 6 + 8 * np.sqrt(max(w, mu, 1)) + w + mu, np.linspace(0, 1, ns)
        grid = np.concatenate([-(z[::-1] ** 2.5) * (40 + scale) / 0.75, z[1:] ** 2.5 * (25 / 0.07 + scale)])
        out = np.empty((len(lams), len(grid)))
        for j, s in enumerate(grid):
            u = np.sort(np.concatenate([s + w * base, mu * base, np.linspace(min(0, s), max(0, s), 60),
                                        [s - 1e-9, s + 1e-9, -1e-9, 1e-9]]))
            r0 = r(f, u / mu) if mu > 0 else np.where(u > 0, 0, np.inf)
            r1 = r(f, (u - s) / w) if w > 0 else np.where(u > s, 0, np.inf)
            h0 = np.exp(-r0)
            ok = h0 > 0
            for i, lam in enumerate(lams):
                e = np.zeros(len(u))
                e[ok] = np.exp(-lam * rho * r1[ok] - (1 - lam) * r0[ok])
                out[i, j] = lam * (s + kap * (w - mu)) - np.trapezoid(h0 - e, u)
        return lams * np.trapezoid(np.exp(out), grid, axis=1)

    best = None
    for rho in (0.9, 0.95) if f == 1 else (1.0,):
        w0 = (np.exp(1 - np.euler_gamma), rho, 1.7959)[f]
        w = w0 + np.linspace(0, 1, nw) ** 2.5 * (150 + 40 * np.sqrt(mu) + 3 * mu)
        weight = 1 / (w * np.log(1 / rho))[:, None] if f == 1 else lams * dq(f, w)[:, None]
        a = inner(0.0, 1.0) + np.trapezoid(np.array([inner(x, rho) for x in w]) * weight, w, axis=0)
        for lam, x in zip(lams, a):
            row = (2 / lam * np.log(20 * x), lam, x)
            best = row if best is None or row < best else best
    return f, mu, best


def simulate(job):
    f, mu, n, seed, path = job
    lib = ctypes.CDLL(path)
    array = np.ctypeslib.ndpointer(float)
    lib.knee.argtypes = [ctypes.c_int, ctypes.c_double, ctypes.c_long, ctypes.c_uint64, array]
    lib.knee.restype = None
    out = np.empty((n, 6))
    lib.knee(f, mu, n, seed, out)
    return f, mu, out


def points(f, mu, rng, top=400.0):
    """The same process, generated separately by thinning."""
    left = mu * max(LEFT[f], -16)
    u = left + np.cumsum(rng.exponential(size=int(2 * (top - left)) + 60))
    return u[(u < top) & (rng.random(len(u)) < np.exp(-r(f, u / mu)))]


def profile(f, u, w, s=None):
    """sup over S (or at given S) of l(S, w), its location, and the weighted mean of the points, by bisection."""
    if s is None:
        a, b = u[0] - 60 * w, u[0] + 60 * w
        for _ in range(50):
            s = (a + b) / 2
            a, b = (s, b) if d(f, (u - s) / w).sum() < w else (a, s)
    y = (u - s) / w
    return s + KAPPA[f] * w - r(f, y).sum(), s, (u * d(f, y)).sum() / w


def lemmas(f):
    """Worst violation (should be at most about 1e-8) of the sample-path inequalities, on random samples."""
    rng = np.random.default_rng(50 + f)
    w0 = constants(f)[4]
    slope = chord = gap = -np.inf
    for _ in range(60):
        u = points(f, rng.choice([0.5, 2.0, 6.0]), rng)
        for _ in range(8):
            lo, hi = np.sort(np.exp(rng.uniform(np.log(0.3), np.log(15), 2)))
            mid = np.exp(rng.uniform(np.log(lo), np.log(hi)))
            (p1, _, m1), (p2, _, m2), (p, _, _) = (profile(f, u, x) for x in (lo, hi, mid))
            x = (mid - lo) / (hi - lo)
            t = (np.sqrt(hi) - np.sqrt(lo)) / (np.sqrt(hi) + np.sqrt(lo))
            chord = max(chord, p - (x * p2 + (1 - x) * p1 + t * (m2 - m1)))
            if f != 1:
                slope = max(slope, p2 - p1 - q(f, hi) + q(f, lo))
        gap = max(gap, max(profile(f, u, w)[0] for w in np.linspace(0.05, w0, 12)) - u[0])
    return f, slope, chord, gap


def brute(f, path, mu=4.0, n=30):
    """The same samples maximized by the code above, on a grid of widths with a parabola at the top.
    Returns the largest distance from the brackets."""
    lib, worst, buf = ctypes.CDLL(path), 0.0, np.empty(200000)
    lib.last.argtypes = [np.ctypeslib.ndpointer(float), ctypes.c_long]
    lib.last.restype = ctypes.c_long
    ws = np.exp(np.arange(np.log(0.02), np.log(40), 0.08))

    def top(v):
        i = int(np.argmax(v))
        if not 0 < i < len(v) - 1:
            return v[i]
        a, b, c = v[i - 1 : i + 2]
        return b - (a - c) ** 2 / (8 * min(a - 2 * b + c, -1e-300))

    for seed in range(n):
        o = simulate((f, mu, 1, 900 + seed, path))[2][0]
        u = buf[: lib.last(buf, len(buf))].copy()
        full = max(u[0], top(np.array([profile(f, u, w)[0] for w in ws[ws > 0.9]])))
        null = max(top(np.array([profile(f, u, w, 0.0)[0] for w in ws])), 0.0 if u[0] > 0 else -np.inf)
        b = 2 * (full - np.array([null, profile(f, u, mu)[0], profile(f, u, mu, 0.0)[0]]))
        worst = max(worst, (o[::2] - b).max(), (b - o[1::2]).max())
    return worst


def modulus(f):
    """Arcsine and second-order bounds on events {at most k points in [0, x]}, whose probability is explicit.
    Returns the largest ratio of left to right side (should be at most 1)."""
    j, j2, *_ = constants(f)
    worst = [0.0, 0.0]
    for x in (0.5, 2.0, 8.0):
        grid = np.linspace(0, x, 2001)
        mean = lambda t: np.trapezoid(np.exp(-r(f, grid / t)), grid)
        for t in (0.3, 1.0, 3.0, 8.0):
            for k in range(4):
                for side in (False, True):
                    p = [poisson.sf(k, mean(v)) if side else poisson.cdf(k, mean(v)) for v in (t * 0.98, t, t * 1.02)]
                    gap = abs(np.arcsin(np.sqrt(p[2])) - np.arcsin(np.sqrt(p[0])))
                    worst[0] = max(worst[0], gap / (np.sqrt(j) * (np.sqrt(1.02 * t) - np.sqrt(0.98 * t))))
                    second = abs(p[0] + p[2] - 2 * p[1]) / (0.02 * t) ** 2
                    worst[1] = max(worst[1], second / np.sqrt(p[1] * (1 - p[1]) * (2 * (j / t) ** 2 + j2 / t**3)))
    return f, worst


def maximum(x, y, se, window, rng):
    """Cubic fit near the top of a curve: maximum, its standard error, argmax and its standard error."""
    near = np.flatnonzero(y > y.max() - window)
    s = slice(near[0], near[-1] + 1)
    x, y, se = x[s] - x.mean(), y[s], se[s]
    design = np.vander(x, 4) / se[:, None]
    solve = np.linalg.pinv(design)
    grid = np.linspace(x[0], x[-1], 2001)
    basis = np.vander(grid, 4)
    fit = solve @ (y / se)
    boot = (basis @ (fit[:, None] + solve @ rng.standard_normal((len(x), 400)))).T
    chi = (((np.vander(x, 4) @ fit - y) / se) ** 2).sum()
    curve = basis @ fit
    return curve.max(), boot.max(1).std(), grid[curve.argmax()], grid[boot.argmax(1)].std(), chi, len(x) - 4


def estimate(pool, path):
    plan = ((0, 1, 12, 100000), (1, 0.5, 6.5, 80000), (2, 0.5, 12, 100000))
    jobs = [(f, mu, n // 4, int(1e6 * f + 1000 * mu + 7) + 10**8 * s, path)
            for f, a, b, n in plan for mu in np.arange(a, b + 0.1, 0.5) for s in range(4)]
    cells = {}
    for f, mu, out in pool.map(simulate, jobs):
        cells.setdefault(f, {}).setdefault(mu, []).append(out)
    rng = np.random.default_rng(1)
    for f, runs in cells.items():
        mus = np.array(list(runs))
        for i, name in enumerate(("scale", "width", "both")):
            quantile, size = [], []
            for o in runs.values():
                o = np.concatenate(o)[:, 2 * i:2 * i + 2].mean(1)
                c, n = np.quantile(o, 0.95), len(o)
                density = (np.mean(o > c - 0.3) - np.mean(o > c + 0.3)) / 0.6
                quantile.append((c, np.sqrt(0.0475 / n) / density))
                size.append([(100 * p, 100 * np.sqrt(p * (1 - p) / n)) for p in (np.mean(o > 3.8415), np.mean(o > 5.9915))])
            quantile, size = np.array(quantile), np.array(size)
            m = mus.mean()
            a = maximum(mus, quantile[:, 0], quantile[:, 1], 0.45, rng)
            b = maximum(mus, size[:, 0, 0], size[:, 0, 1], 3, rng)
            c = maximum(mus, size[:, 1, 0], size[:, 1, 1], 0.8, rng)
            print(f"{FAMILIES[f]:18s} {name}: quantile {a[0]:.3f} ({a[1]:.3f}) at mu {a[2]+m:.2f} ({a[3]:.2f}), "
                  f"fit chi2 {a[4]:.1f} on {a[5]}; size of 3.84 {b[0]:.1f} ({b[1]:.1f}), of 5.99 {c[0]:.2f} ({c[1]:.2f})", flush=True)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as folder, ProcessPoolExecutor(4) as pool:
        source, path = Path(folder) / "knee.c", str(Path(folder) / "knee.so")
        source.write_text(C_CODE)
        subprocess.run(["gcc", "-O3", "-march=native", "-ffast-math", "-shared", "-fPIC", str(source), "-o", path, "-lmvec", "-lm"], check=True)
        if "--estimate" in sys.argv:
            estimate(pool, path)
            sys.exit()
        print("constants J, J2, K, K1, w0")
        for name, row in zip(FAMILIES, pool.map(constants, range(3))):
            print(f"  {name:18s}", *(f"{x:.4f}" for x in row))
        print("sample-path inequalities, largest violation: slope of p, chord, widths below w0")
        for f, *row in pool.map(lemmas, range(3)):
            print(f"  {FAMILIES[f]:18s}", *(f"{x:.1e}" for x in row))
        print("modulus in mu, largest ratio of the change to its bound: arcsine, second order")
        for f, row in pool.map(modulus, range(3)):
            print(f"  {FAMILIES[f]:18s}", *(f"{x:.3f}" for x in row))
        print("explicit tail: mu, smallest c with A exp(-lam c/2) <= .05, its lam and A")
        for f, mu, row in pool.map(explicit, [(f, mu, 40, 90, 500) for f in range(3) for mu in (0.0, 1.0, 4.0, 8.0)]):
            print(f"  {FAMILIES[f]:18s} {mu:4.0f} {row[0]:6.2f} {row[1]:5.2f} {row[2]:8.0f}")
        print("simulated 95% quantiles: scale, width, both")
        slow = [pool.submit(brute, f, path) for f in range(3)]
        for f, mu, o in pool.map(simulate, [(f, mu, 20000, 77 + f, path) for f in range(3) for mu in (0.0, 4.0, 7.5)]):
            mid = (o[:, ::2] + o[:, 1::2]) / 2
            line = f"  {FAMILIES[f]:18s} {mu:4.1f} " + " ".join(f"{x:5.2f}" for x in np.quantile(mid, 0.95, axis=0))
            line += f" | widest bracket {(o[:, 1::2] - o[:, ::2]).max():.4f}"
            if mu == 0:  # D for both = chi2_2 + independent gain
                x = np.linspace(0, 12, 2401)
                gain = np.minimum(mid[:, 1] / 2, x[:, None] / 2)
                tail = np.exp(-x / 2) * np.exp(gain).mean(1)
                line += f" | both, from the gain: {x[tail > 0.05][-1]:.2f}, P(gain > 0) {np.mean(mid[:, 1] > 1e-9):.3f}"
            if mu == 4:
                line += f" | 30 samples by brute force leave the brackets by at most {slow[f].result():.4f}"
            print(line, flush=True)
