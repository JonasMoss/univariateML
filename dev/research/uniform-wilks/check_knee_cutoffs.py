"""Checks for knee-cutoffs.md: the constants, the inequalities behind the certified maximization,
and a small simulation. --estimate reproduces the table of estimates (about six core minutes). Needs gcc.
--functions F KIND computes the worst case over mu for the nulls of lost-knee.md, in up to four minutes. F is 0, 1, 2 as in
FAMILIES. KIND is main (all three parameters, S + kappa (W - mu) = 0, width), slanted, tail, mean (F = 1 is the inverse Burr
here), linear (generic mixes of S and W) or fits (full fits of the Burr at n = 300).
"""
import atexit
import ctypes
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ProcessPoolExecutor
from functools import lru_cache
from pathlib import Path

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, minimize_scalar
from scipy.special import exp1, expit, gammaln, log_ndtr, ndtr
from scipy.stats import chi2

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
static const double REACH[3]={116.4,54.1,29.0};  /* max_x (x+YCUT)/-(x+kappa-(1-EPS)R(-x)), rounded up */
typedef struct {u64 s[4]; double U[MAXN]; double b[1024]; int nb; int n; double T,a,mu; int fam; double A,g,Wx,bx,next; int keep; } St;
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
  for(;;){double u=q->next>0?q->next:t+ex(q); q->next=0; if(u>T){if(q->keep)q->next=u;break;} t=u;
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
/* l on the line S=A-g W through the half plane, and its slope in c=1/W apart from the term linear in W; concave in c */
static double on(St*q,double W,double*Kc){double A,B,C,D,b=q->A/W-q->g;sums(q,1/W,b,&A,&B,&C,&D);*Kc=D-q->A*B;return q->A+(KAP[q->fam]-q->g)*W-A;}
typedef struct {double W,v,K,b;} Kn;
/* certified bracket of max over the knots' range; best on entry = value known to be attained */
static void refine(St*q,Kn*k,int m,int null,double tol,double*best,double*ub){
  double B=*best;for(int i=0;i<m;i++)if(k[i].v>B){B=k[i].v;q->Wx=k[i].W;q->bx=k[i].b;}
  double top=B; static __thread Kn st[400]; 
  for(int i=0;i+1<m;i++){ int s=0; st[s++]=k[i+1]; Kn L=k[i];
    while(s){Kn H=st[s-1];double d=log(H.W/L.W);double g=H.K/H.W-L.K/L.W; /* H wider */
      double u=fmax(L.v,H.v)+(g>0?tanh(d/4)*g:0);
      if(u<=B+tol||s>390||d<1e-7){ if(u>top)top=u; L=H;s--; continue;}
      Kn M;M.W=sqrt(L.W*H.W); M.b=null?0:0.5*(L.b*L.W+H.b*H.W)/M.W; M.v=null?on(q,M.W,&M.K):prof(q,M.W,&M.b,&M.K); if(M.v>B){B=M.v;q->Wx=M.W;q->bx=M.b;} st[s++]=M;}}
  if(B>top)top=B; *best=B;*ub=top;}
static __thread St qq;
long last(double*x,long m){long n=qq.n<m?qq.n:m;for(long i=0;i<n;i++)x[i]=qq.U[i];return n;}
static void start(St*q,int fam,double mu,u64 seed){u64 z=seed;
  for(int i=0;i<4;i++){z+=0x9e3779b97f4a7c15ULL;u64 x=z;x=(x^(x>>30))*0xbf58476d1ce4e5b9ULL;x=(x^(x>>27))*0x94d049bb133111ebULL;q->s[i]=x^(x>>31);}
  q->nb=0;q->fam=fam;q->mu=mu;q->next=0;q->keep=0;}
/* sample s of a stream: the same points for every null */
static void sample(St*q,int fam,double mu,u64 seed,long s){start(q,fam,mu,seed+0xd1342543de82ef95ULL*(u64)(s+1));q->keep=1;}
/* draw the points, then bracket the global maximum; returns the widest width that can reach the value b0. use 0: maxima over
   the widths at S=0. use 1: nulls through the truth, whose value is b0. use 2: all values within 9 of the maximum. */
static double top(St*q,int use,double tol,double*M,double*Mu){
  static __thread Kn k[4000]; int fam=q->fam,m=0; double mu=q->mu,K,b0,t0,Wm,Wn,T=150+(fam==2?8:25)*mu;
  q->n=0;q->T=0;q->a=0;
  for(int g=0;g<200;g++){ grow(q,T); b0=q->U[0]>0?0:-1e300; t0=q->a/(1-EPS);
    for(int i=0;i<4;i++){double v=at(q,(mu>1?mu:1)*(0.6+0.6*i),0,&K);if(v>b0)b0=v;}
    if(use){ b0=mu>0?at(q,mu,0,&K):0; if(use==2)b0=fmax(q->U[0],b0)-9; }
    Wm=fmax((t0-q->U[0])/MARGIN[fam],WMIN[fam]); Wn=fmax((t0-b0)/MARGIN[fam],Wm);
    double need=use?t0+REACH[fam]*(t0-b0)+10:1.02*YCUT[fam]*Wn+10; if(q->n-(1-EPS)*T+q->a<35&&need<T+40)need=T+40;
    if(need<=T)break; T=need*1.05;}
  *M=q->U[0];q->Wx=0;
  for(double W=WMIN[fam];;W*=exp(.25)){ if(W>Wm)W=Wm; k[m].W=W; k[m].b=m?k[m-1].b*k[m-1].W/W:q->U[0]/W; k[m].v=prof(q,W,&k[m].b,&k[m].K); m++; if(W>=Wm)break;}
  refine(q,k,m,0,tol,M,Mu); return Wn;}
/* bracket of the maximum on the line S=A-g W over widths up to Wn; on entry *N0 is a value below which nothing matters */
static void line(St*q,double A,double g,double Wn,double tol,double*N0,double*Nu){
  static __thread Kn r[4000]; int m=0; double h=KAP[q->fam]-g,cap=*N0;
  int wall=A<=q->U[0]+1e-12*(1+fabs(A));                     /* width 0 is allowed */
  q->A=A;q->g=g; if(wall&&A>*N0)*N0=A;
  for(double W=Wn;;W/=exp(.25)){ r[m].W=W;r[m].b=0;r[m].v=on(q,W,&r[m].K); if(r[m].v>*N0)*N0=r[m].v; m++;
    if(wall){ if(h*W<=0.25*tol){cap=A+fmax(h,0)*W;break;} }
    else if(r[m-1].K<=0){ cap=r[m-1].v+fmax(-h,0)*W; if(-h*W<=0.25*tol||cap<=*N0)break; }
    if(m>3990){cap=1e300;break;} }
  for(int i=0;i<m/2;i++){Kn t=r[i];r[i]=r[m-1-i];r[m-1-i]=t;}
  refine(q,r,m,1,tol,N0,Nu); if(cap>*Nu)*Nu=cap;}
/* per sample: lower and upper value of D for scale, width, both */
void knee(int fam,double mu,long N,u64 seed,double*out){
  St*q=&qq;const double tol=0.002; start(q,fam,mu,seed);
  for(long s=0;s<N;s++){ double M,Mu,K,Wn=top(q,0,tol,&M,&Mu),u1=q->U[0],N0=-1e300,Nu;
    line(q,0,0,Wn,tol,&N0,&Nu);
    double b=mu>0?u1/mu:0,w=mu>0?prof(q,mu,&b,&K):u1,j=mu>0?at(q,mu,0,&K):0,*o=out+6*s;
    o[0]=2*(M-Nu);o[1]=2*(Mu-N0);o[2]=2*(M-w);o[3]=2*(Mu-w);o[4]=2*(M-j);o[5]=2*(Mu-j);}}
/* sup of l over the part of the half plane where eS S+eW (W-mu)=t, or F if that is larger */
static double slice(St*q,double eS,double eW,double t,double F,double Wn,double tol){
  double K,v=F,u;
  if(fabs(eS)<1e-12){ double W=q->mu+t/eW,b=q->U[0]/fmax(W,1e-9); if(W>Wn||W<-1e-9)return F; return fmax(F,W<1e-9?q->U[0]:prof(q,W,&b,&K)); }
  double A=(t+eW*q->mu)/eS,g=eW/eS,Y=YCUT[q->fam]; if(A>=q->T)return F;
  if(Y>g)Wn=fmin(Wn,(q->T-A)/(Y-g));                       /* beyond that the points do not reach, and l<F */
  line(q,A,g,Wn,tol,&v,&u); return v;}
/* D for the point null, and for the nulls eS S+eW (W-mu)=0 in e */
void held(int fam,double mu,long N,u64 seed,int ne,double*e,double*out){
  St*q=&qq;
  for(long s=0;s<N;s++){ sample(q,fam,mu,seed,s); double M,Mu,K,Wn=top(q,1,.002,&M,&Mu),j=mu>0?at(q,mu,0,&K):0,*o=out+(ne+1)*s;
    o[0]=2*(Mu-j); for(int i=0;i<ne;i++)o[i+1]=fmax(0,2*(Mu-slice(q,e[2*i],e[2*i+1],0,j,Wn,.002)));}}
/* D for the point null and for curves S_c(W), given at nw widths each. S0 is S_c(0).
   A coarse pass over every
   eighth width, a fine pass near each peak within 1 of the best, and a parabola at the top. S=1e300 means no point. */
void curves(int fam,double mu,long N,u64 seed,int nc,int nw,double*w,double*S,double*S0,double*out){
  St*q=&qq; static __thread double v[16000];
  for(long s=0;s<N;s++){ sample(q,fam,mu,seed,s); double M,Mu,K,j; top(q,1,.002,&M,&Mu); j=mu>0?at(q,mu,0,&K):0; double*o=out+(nc+1)*s; o[0]=2*(Mu-j);
    for(int c=0;c<nc;c++){ double*Sc=S+nw*c,B=S0[c]<=q->U[0]&&S0[c]>j?S0[c]:j,C=B; int bi=-1;
      for(int i=0;i<nw;i++)v[i]=-1e301;
      for(int fine=0;fine<2;fine++)for(int i=0;i<nw;i+=8){ int lo=i,hi=i;
        if(fine){ double a=i>=8?v[i-8]:-1e301,b=i+8<nw?v[i+8]:-1e301; if(v[i]<C-1||v[i]<a||v[i]<b)continue; lo=i>7?i-7:0;hi=i+7<nw?i+7:nw-1; }
        for(int k=lo;k<=hi;k++){ if(fine&&k%8==0)continue; double W=w[nw*c+k],s=Sc[k]; if(s+YCUT[fam]*W>q->T){v[k]=-1e300;continue;}
          v[k]=at(q,W,s/W,&K); if(v[k]>B){B=v[k];bi=k;} if(!fine&&v[k]>C)C=v[k]; } }
      if(bi>0&&bi<nw-1&&v[bi-1]>-1e299&&v[bi+1]>-1e299){ double a=v[bi-1],b=v[bi],d=v[bi+1],h=a-2*b+d; if(h<0)B=b-(a-d)*(a-d)/(8*h); }
      o[c+1]=fmax(0,2*(Mu-B)); } } }
/* D for the nulls eS S+eW (W-mu)=t at 2H+1 values of t, close enough that sqrt(D) moves by less than .25, up to D=18 */
void profile(int fam,double mu,long N,u64 seed,double eS,double eW,int H,double*ts,double*out){
  St*q=&qq;
  for(long s=0;s<N;s++){ sample(q,fam,mu,seed,s); double M,Mu,Wn=top(q,2,.002,&M,&Mu),Wx=q->Wx,Sx=Wx>0?q->bx*Wx:q->U[0],tx=eS*Sx+eW*(Wx-mu),tw=fabs(eS)<1e-12?1e300:eS*q->U[0]-eW*mu,e=1e-6*(1+fabs(tw)),*t=ts+(2*H+1)*s+H,*o=out+(2*H+1)*s+H;
    t[0]=tx;o[0]=fmax(0,2*(M-slice(q,eS,eW,tx,M-9,Wn,.002)));
    for(int side=-1;side<2;side+=2){ int i=0,end=0; double at=tx,x=sqrt(o[0]),step=1;
      while(i<H){ if(!end&&x<4.2){ double y=at+side*step; int last=fabs(eS)<1e-12&&(y/eW<=-mu); if(last)y=-mu*eW;
          if((y-tw)*side>-e&&(at-tw)*side<.9*e){y=(at-tw)*side<-1.1*e?tw-side*e:tw+side*e;step=.1;} /* D jumps where the line leaves the wall */
          double z=sqrt(fmax(0,2*(M-slice(q,eS,eW,y,M-9,Wn,.002)))),move=fabs(z-x);
          if(move>.25&&fabs(y-at)>1e-4*(1+fabs(at))){step=.5*fabs(y-at);continue;}
          at=y;x=z;end=last; if(move<.12)step*=2; i++; t[side*i]=at;o[side*i]=x*x; }
        else { i++; t[side*i]=at;o[side*i]=1e9; } } } } }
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


def q(f, w):
    """max over y of kappa w - w y - r(y)"""
    if f == 0:
        return KAPPA[0] * w + w * np.log(w) - w
    return -minimize_scalar(lambda y: w * y + r(f, y), bounds=(-w - 5, 9), method="bounded", options={"xatol": 1e-11}).fun


def constants(f):
    def total(g, a, b=45.0):
        k = np.linspace(a, b, 40)
        return sum(quad(g, x, y, epsabs=1e-12)[0] for x, y in zip(k[:-1], k[1:]))

    h = lambda y: np.exp(-r(f, y))
    a = LEFT[f]
    j = total(lambda y: (y * d(f, y)) ** 2 * h(y), a)
    k = total(h, a, 0) + total(lambda y: 1 - h(y), 0)
    w0 = (np.exp(1 - np.euler_gamma), 1.0, None)[f] or brentq(lambda w: q(2, w), 1.5, 2)
    return j, k, w0


array = np.ctypeslib.ndpointer(float)


@lru_cache
def library():
    """Compile the code above; returns the path."""
    folder = tempfile.mkdtemp()
    atexit.register(shutil.rmtree, folder, True)
    source, path = Path(folder) / "knee.c", str(Path(folder) / "knee.so")
    source.write_text(C_CODE)
    subprocess.run(["gcc", "-O3", "-march=native", "-ffast-math", "-shared", "-fPIC", str(source), "-o", path, "-lmvec", "-lm"], check=True)
    return path


def simulate(job):
    f, mu, n, seed, path = job
    lib = ctypes.CDLL(path)
    lib.knee.argtypes = [ctypes.c_int, ctypes.c_double, ctypes.c_long, ctypes.c_uint64, array]
    lib.knee.restype = None
    out = np.empty((n, 6))
    lib.knee(f, mu, n, seed, out)
    return f, mu, out


def nulls(f, mu, n, seed, e):
    """D in units of the points for the point null and for the nulls e . (S, W - mu) = 0, one row of e each."""
    lib, e = ctypes.CDLL(library()), np.array(e, float).reshape(-1, 2)
    lib.held.argtypes = [ctypes.c_int, ctypes.c_double, ctypes.c_long, ctypes.c_uint64, ctypes.c_int, array, array]
    lib.held.restype = None
    out = np.empty((n, len(e) + 1))
    lib.held(f, mu, n, seed, len(e), e, out)
    return out


def profiles(f, mu, n, seed, e, half=80):
    """For each sample a grid of t and D for the null e . (S, W - mu) = t; D is 1e9 past the ends."""
    lib = ctypes.CDLL(library())
    lib.profile.argtypes = [ctypes.c_int, ctypes.c_double, ctypes.c_long, ctypes.c_uint64, ctypes.c_double, ctypes.c_double, ctypes.c_int, array, array]
    lib.profile.restype = None
    t, out = np.empty((n, 2 * half + 1)), np.empty((n, 2 * half + 1))
    lib.profile(f, mu, n, seed, *e, half, t, out)
    used = (out < 1e8).any(0)
    used[1:-1] |= used[2:] | used[:-2]
    return t[:, used], out[:, used]


def big_psi(f, y):
    """Integral of exp(-r) from -infinity to y."""
    if f == 0:
        return np.where(y > 30, y - KAPPA[0], exp1(np.exp(-np.minimum(y, 30))))
    return np.logaddexp(0, y) if f == 1 else y * ndtr(y) + np.exp(-y * y / 2) / np.sqrt(2 * np.pi)


def mean_curve(f, mu, t, step=0.02):
    """Widths W and S = t {g(W/t) - g(mu/t)}, the null of the mean for n a -> t: transformed gamma, or inverse Burr with W < t."""
    if f == 0:
        w = np.append(0, np.exp(np.arange(np.log(1e-3), np.log(300), step)))
        return w, t * (gammaln(1 + w / t) - gammaln(1 + mu / t))
    u = np.arange(-14, 45, step)       # W / t = 1 / (1 + e^-u), since S has a pole at W = t
    v, rest = np.append(0, expit(u)), np.append(1, expit(-u))
    s = t * (-np.log(np.sinc(np.minimum(v, rest))) + np.log(np.maximum(v / rest, 1)) + np.log(np.sinc(mu / t)))
    return t * v, np.where(s < 60 + 5 * mu, s, 1e300)       # U_(1) is of order one, so a larger S has no chance


def tail_curve(f, mu, zeta, step=0.02):
    """The null W Psi((zeta - S) / W) = mu Psi(zeta / mu) of a tail probability."""
    w = np.exp(np.arange(np.log(1e-3), np.log(300), step))
    level = mu * big_psi(f, zeta / mu) if mu else zeta
    x = level / w
    lo, hi = np.full(w.shape, (-6.5, -700.0, -35.0)[f]), x + 3
    for _ in range(60):
        y = (lo + hi) / 2
        up = big_psi(f, y) < x
        lo, hi = np.where(up, y, lo), np.where(up, hi, y)
    return np.append(0, w), np.append(zeta - level, zeta - w * hi)


def curves(f, mu, n, seed, null, values, step=0.02):
    """D for the point null and for the curve null(f, mu, value), widths from 0 and S, at each value."""
    w, s = np.array([null(f, mu, v, step) for v in values]).transpose(1, 0, 2)
    end, w, s = s[:, 0].copy(), w[:, 1:].copy(), s[:, 1:].copy()
    lib = ctypes.CDLL(library())
    lib.curves.argtypes = [ctypes.c_int, ctypes.c_double, ctypes.c_long, ctypes.c_uint64, ctypes.c_int, ctypes.c_int, array, array, array, array]
    lib.curves.restype = None
    out = np.empty((n, len(values) + 1))
    lib.curves(f, mu, n, seed, len(values), w.shape[1], w, s, end, out)
    return out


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
    w0 = constants(f)[2]
    chord = gap = -np.inf
    for _ in range(60):
        u = points(f, rng.choice([0.5, 2.0, 6.0]), rng)
        for _ in range(8):
            lo, hi = np.sort(np.exp(rng.uniform(np.log(0.3), np.log(15), 2)))
            mid = np.exp(rng.uniform(np.log(lo), np.log(hi)))
            (p1, _, m1), (p2, _, m2), (p, _, _) = (profile(f, u, x) for x in (lo, hi, mid))
            x = (mid - lo) / (hi - lo)
            t = (np.sqrt(hi) - np.sqrt(lo)) / (np.sqrt(hi) + np.sqrt(lo))
            chord = max(chord, p - (x * p2 + (1 - x) * p1 + t * (m2 - m1)))
        gap = max(gap, max(profile(f, u, w)[0] for w in np.linspace(0.05, w0, 12)) - u[0])
    return f, chord, gap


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


def maximum(x, y, se, window, rng):
    """Cubic fit near the top of a curve: maximum, its standard error, argmax and its standard error."""
    near = np.flatnonzero(y > y.max() - window)
    s = slice(near[0], near[-1] + 1)
    middle = x.mean()
    x, y, se = x[s] - middle, y[s], se[s]
    design = np.vander(x, 4) / se[:, None]
    solve = np.linalg.pinv(design)
    grid = np.linspace(x[0], x[-1], 2001)
    basis = np.vander(grid, 4)
    fit = solve @ (y / se)
    boot = (basis @ (fit[:, None] + solve @ rng.standard_normal((len(x), 400)))).T
    chi = (((np.vander(x, 4) @ fit - y) / se) ** 2).sum()
    curve = basis @ fit
    return curve.max(), boot.max(1).std(), grid[curve.argmax()] + middle, grid[boot.argmax(1)].std(), chi, len(x) - 4


# Nulls of lost-knee.md at the values zeta / mu and t / mu. The width null is the limit at the left end.
ZETA = ((-1.5, -1, -0.5, 0, 0.5, 2), (-4, -2, -1, 0, 0.5, 2), (-3, -2, -1, 0, 0.5, 2))
T = ((0.01, 0.03, 0.1, 0.3, 1, 3), (1.02, 1.25, 1.5, 3))
ANGLES = np.arange(1, 12) * np.pi / 12


def cell(job):
    """95% quantiles at one mu and their standard errors. Every cell and kind has its own random numbers."""
    f, mu, kind, n = job
    seed = int(np.random.SeedSequence([f, round(1000 * mu), ("main", "tail", "mean", "slanted", "linear").index(kind)]).generate_state(1, np.uint64)[0])
    line = (1, KAPPA[f])                                    # S + kappa (W - mu) = 0
    extra = 0
    if kind == "main":
        D = nulls(f, mu, n, seed, [line, (0, 1)])
    elif kind == "linear":
        D = nulls(f, mu, n, seed, [(np.cos(a), np.sin(a)) for a in ANGLES])[:, 1:]
    elif kind == "slanted":                                 # change of the quantile from c = 0, as a change of the size there
        from engine import slanted
        D = nulls(f, mu, n, seed, [line])[:, 1]
        t, P = profiles(f, mu, n, seed, np.array(line) / np.hypot(*line))
        q = np.quantile(D, 0.95)
        density = (np.mean(D > q - 0.3) - np.mean(D > q + 0.3)) / 0.6
        gain = np.array([slanted(t, P, np.hypot(*line) / c, q) - (D > q) for c in (0.1, 0.3, 0.6, 1)]) / density
        return mu, np.c_[gain.mean(1), gain.std(1) / np.sqrt(n)]
    else:
        D = curves(f, mu, n, seed, *((tail_curve, mu * np.array(ZETA[f])) if kind == "tail" else (mean_curve, mu * np.array(T[f]))))[:, 1:]
    out = []
    for i, x in enumerate(D.T):
        if kind == "main" and i == 0:                       # all three parameters: add an independent chi2_1
            g = lambda c: chi2.sf(c - x, 1)
            c = brentq(lambda c: g(c).mean() - 0.05, 4, 20)
            out.append((c, g(c).std() / np.sqrt(n) / ((g(c - 0.1) - g(c + 0.1)).mean() / 0.2)))
        else:
            c = np.quantile(x, 0.95)
            out.append((c, np.sqrt(0.0475 / n) / max((np.mean(x > c - 0.3) - np.mean(x > c + 0.3)) / 0.6, 1e-9)))
    return mu, np.array(out)


def burr_fits(job):
    """D for all three parameters from full Burr fits: check_knee.py frees the index, and here it is held as well."""
    import check_knee
    mu, n, reps, seed = job
    both = check_knee.finite_closed(("Burr", n, mu, reps, seed))[3]
    z = -np.log(np.random.default_rng(seed).random((reps, n))) * n / mu
    z += np.log(-np.expm1(-z))                              # the same samples
    v = mu / n * (z + np.logaddexp(0, -z)).mean(1)          # z + r(z) is exponential when s and w are known
    return both + 2 * n * (v - 1 - np.log(v))


def functions(pool, f, kind):
    """Worst case over mu for the nulls of lost-knee.md: a cubic through the top of each quantile curve."""
    if kind == "fits":
        D = np.concatenate(list(pool.map(burr_fits, [(4.25, 300, 750, 7000 + s) for s in range(16)])))
        c, size = np.quantile(D, 0.95), np.mean(D > 9.97)
        density = (np.mean(D > c - 0.5) - np.mean(D > c + 0.5))
        print(f"Burr fits, n 300, mu 4.25: quantile {c:.2f} ({np.sqrt(0.0475 / len(D)) / density:.2f}), size of 9.97 {size:.4f} ({np.sqrt(size / len(D)):.4f})")
        return
    if kind == "slanted":
        for mu, q in pool.map(cell, [(f, mu, kind, 10000) for mu in (0.0, 1.0, *((3.0, 4.0, 5.0), (1.5, 2.0, 2.5), (3.0, 3.5, 4.0))[f])]):
            print(f"{FAMILIES[f]} mu {mu}: change at c = .1, .3, .6, 1:", " ".join("%+.3f (%.3f)" % tuple(x) for x in q), flush=True)
        return
    names = {"main": ("all three", "S + kappa (W - mu) = 0", "width"), "tail": [f"tail, zeta / mu = {v}" for v in ZETA[f]],
             "mean": [f"mean, t / mu = {v}" for v in T[min(f, 1)]], "linear": [f"linear, angle {a:.2f}" for a in ANGLES]}[kind]
    mus = np.arange(0.5, (12.1, 7.6, 12.1)[f], 0.5)
    rows = list(pool.map(cell, [(f, mu, kind, {"main": 50000, "linear": 10000}.get(kind, 20000)) for mu in mus]))
    q, rng = np.array([r[1] for r in rows]), np.random.default_rng(1)
    for i, name in enumerate(names):
        a = maximum(mus, q[:, i, 0], q[:, i, 1], 0.45, rng)
        print(f"{FAMILIES[f]:18s} {name}: {a[0]:.3f} ({a[1]:.3f}) at mu {a[2]:.2f}, fit chi2 {a[4]:.1f} on {a[5]}; largest cell {q[:, i, 0].max():.2f}", flush=True)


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
            a = maximum(mus, quantile[:, 0], quantile[:, 1], 0.45, rng)
            b = maximum(mus, size[:, 0, 0], size[:, 0, 1], 3, rng)
            c = maximum(mus, size[:, 1, 0], size[:, 1, 1], 0.8, rng)
            print(f"{FAMILIES[f]:18s} {name}: quantile {a[0]:.3f} ({a[1]:.3f}) at mu {a[2]:.2f} ({a[3]:.2f}), "
                  f"fit chi2 {a[4]:.1f} on {a[5]}; size of 3.84 {b[0]:.1f} ({b[1]:.1f}), of 5.99 {c[0]:.2f} ({c[1]:.2f})", flush=True)


if __name__ == "__main__":
    path = library()
    with ProcessPoolExecutor(2) as pool:
        if "--functions" in sys.argv:
            functions(pool, int(sys.argv[-2]), sys.argv[-1])
            sys.exit()
        if "--estimate" in sys.argv:
            estimate(pool, path)
            sys.exit()
        print("constants J, K, w0")
        for name, row in zip(FAMILIES, pool.map(constants, range(3))):
            print(f"  {name:18s}", *(f"{x:.4f}" for x in row))
        print("sample-path inequalities, largest violation: chord, widths below w0")
        for f, *row in pool.map(lemmas, range(3)):
            print(f"  {FAMILIES[f]:18s}", *(f"{x:.1e}" for x in row))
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
