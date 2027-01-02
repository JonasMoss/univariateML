// Conditional search for monotone normal quantile transformations.
// Scores and observed information come from implicit differentiation,
// with the normal coordinate solved once per observation and evaluation.
#pragma once
#include "transform.hpp"
#include "../norm/mle.hpp"
#include "../../core/likelihood_polish.hpp"
#include <array>
#include <vector>

namespace cppunivariate { namespace g_transform {

typedef std::array<Real,4> Point;
typedef std::array<Point,4> Matrix;
typedef std::array<bool,4> Mask;
typedef accuracy_detail::Jet Jet;

inline Jet exprel(const Jet& u) {
  if (std::abs(u.v)>.125) return accuracy_detail::expm1(u)/u;
  // Value and first two derivatives through the removable singularity.
  Real a=1,b=Real(1)/2,d=Real(1)/3,term=1;
  for (int i=1;i<=14;++i) {
    term*=u.v/i;
    a+=term/(i+1);
    b+=term/(i+2);
    d+=term/(i+3);
  }
  return accuracy_detail::compose(u,a,b,d);
}

struct Evaluation {
  Real value=0;
  Point gradient{};
  Matrix info{};
};

// Sign convention: x = mu + exp(b)*T(z,g,t). Let L=-z^2/2-log(T_z).
// The three jet coordinates are z,g,t. In an observation's local chart,
// d²L = d(z,g,t)' (L'' - L_z/T_z T'') d(z,g,t) + L_z/T_z d²y,
// y=(x-mu)/exp(b).  Location increments are measured in units of scale.
template<bool H>
inline bool contribute(Evaluation& out,Real y,Real z,Real g,Real t,const Mask& free) {
  Jet u(z),v(g),w(t);
  u.g[0]=1; v.g[1]=1; w.g[2]=1;
  const Jet zz=u*u, a=u*v;
  Jet f,j;
  if constexpr (H) {
    const Jet e=accuracy_detail::exp(w*zz/2);
    f=u*exprel(a)*e;
    j=accuracy_detail::exp(a)*e+w*u*f;
  } else {
    const Real b=std::tanh(a.v/2),s=(1-b)*(1+b);
    const Jet skew=accuracy_detail::compose(a,1+c*b,c*s/2,-c*b*s/2);
    const Jet e=accuracy_detail::exp(w*accuracy_detail::log1p(zz));
    f=u*skew*e;
    const Jet skew1=accuracy_detail::compose(a,c*s/2,-c*b*s/2,c*s*(3*b*b-1)/4);
    j=e*(skew*(1+2*w*zz/(1+zz))+a*skew1);
  }
  if (!(j.v>0 && std::isfinite(j.v))) return false;
  const Jet l=-zz/2-accuracy_detail::log(j);
  const Real b=l.g[0]/j.v;
  const Point dz{{-1/j.v,-y/j.v,-f.g[1]/j.v,-f.g[2]/j.v}};
  const auto h=[&](int i,int k) { return b*f.h[i][k]-l.h[i][k]; };
  for (int i=0;i<4;++i) if (free[i]) {
    out.gradient[i]+=l.g[0]*dz[i]+(i>1 ? l.g[i-1] : (i==1 ? -1 : 0));
    for (int k=0;k<=i;++k) if (free[k]) {
      Real d=h(0,0)*dz[i]*dz[k];
      if (i>1) d+=h(i-1,0)*dz[k];
      if (k>1) d+=h(k-1,0)*dz[i]+h(i-1,k-1);
      if (i==1) d-=b*(k==0 ? 1 : y);
      out.info[i][k]+=d;
    }
  }
  return true;
}

template<bool H>
inline Evaluation evaluate(const std::vector<Real>& x,const Point& p,const Mask& free,bool derivatives) {
  Evaluation f;
  const Real s=std::exp(p[1]);
  if (!(p[3]>=0 && s>0 && std::isfinite(s) && std::isfinite(p[0]) &&
        std::isfinite(p[2]) && std::isfinite(p[3]))) {
    f.value=-INFINITY;
    return f;
  }
  for (Real v:x) {
    const auto root=inverse<H>(v,p[0],s,p[2],p[3]);
    f.value-=root.z*root.z/2+root.log_jac;
    if (!std::isfinite(f.value) ||
        (derivatives && !contribute<H>(f,(v-p[0])/s,root.z,p[2],p[3],free))) {
      f.value=-INFINITY;
      return f;
    }
  }
  f.value=f.value/x.size()-p[1]-half_log_tau;
  if (derivatives) {
    for (int i=0;i<4;++i) if (free[i]) {
      f.gradient[i]/=x.size();
      for (int j=0;j<=i;++j) if (free[j]) f.info[i][j]/=x.size();
    }
  }
  return f;
}

// Solve in local coordinates (mu/sigma, log sigma, g, tail).
// The last two coordinates use a relative unit away from zero.
inline bool direction(const Evaluation& f,const Mask& free,const Point& units,
                      Real damping,Point& step) {
  Matrix l{};
  for (int i=0;i<4;++i) if (free[i]) {
    for (int j=0;j<=i;++j) if (free[j]) {
      Real v=f.info[i][j]*units[i]*units[j]+(i==j ? damping : 0);
      for (int k=0;k<j;++k) v-=l[i][k]*l[j][k];
      if (i==j) {
        if (!(v>0 && std::isfinite(v))) return false;
        l[i][i]=std::sqrt(v);
      } else l[i][j]=v/l[j][j];
    }
    Real v=f.gradient[i]*units[i];
    for (int k=0;k<i;++k) v-=l[i][k]*step[k];
    step[i]=v/l[i][i];
  }
  for (int i=3;i>=0;--i) if (free[i]) {
    Real v=step[i];
    for (int k=i+1;k<4;++k) v-=l[k][i]*step[k];
    step[i]=v/l[i][i];
    if (!std::isfinite(step[i])) return false;
  }
  return true;
}

// The g-and-k density next to its median grows with the skew: at u=g*z/2 with
// u*tanh(u)=-1 the derivative of the transform falls to 1-c*|u|, about 0.04, on
// an interval of width O(1/g). Small samples can have their maximum there, with
// one observation in the interval. Put that interval at an observation and
// profile a free scale. A free location takes the given absolute skew. A held
// location fixes the skew from the scale instead. Long samples try 25 order
// statistics. Returns the best point, or a value of -infinity.
struct Shoulder {
  Point at{};
  Real value=-INFINITY;
};

inline Shoulder shoulder(const std::vector<Real>& x,Point p,const Mask& free,Real skew) {
  const Real u=1.199678640257734;
  const Real range=x.back()-x.front();
  Shoulder best;
  if (!(range>0)) return best;
  const std::size_t n=x.size(),tries=std::min<std::size_t>(n,25);
  const Real held=p[0];
  for (std::size_t j=0;j<tries;++j) for (int sign:{-1,1}) {
    const Real datum=x[tries==n ? j : j*(n-1)/(tries-1)];
    // With positive skew the interval lies below the median.
    if (!free[0] && !(sign*(held-datum)>0)) continue;
    const Real unit=forward<false>(-u*2/(sign*skew),0,1,sign*skew,p[3]);
    const auto value=[&](Real b) {
      p[1]=b;
      if (free[0]) {
        p[2]=sign*skew;
        p[0]=datum-std::exp(b)*unit;
      } else {
        const Real first=2*u*(1-c*std::tanh(u))*std::exp(b)/std::abs(held-datum);
        Real g=first;
        for (int i=0;i<8;++i) g=first*std::exp(p[3]*std::log1p(4*u*u/(g*g)));
        if (!std::isfinite(g)) return -Real(INFINITY);
        p[2]=sign*g;
      }
      const Real v=evaluate<false>(x,p,Mask{},false).value;
      if (v>best.value) {best.value=v; best.at=p;}
      return v;
    };
    if (!free[1]) {value(p[1]); continue;}
    // Golden section on the log scale, relative to the range.
    const Real golden=.6180339887498949;
    Real a=std::log(range)-6,d=a+8;
    Real l=d-golden*(d-a),r=a+golden*(d-a),vl=value(l),vr=value(r);
    for (int i=0;i<16;++i) {
      if (vl>vr) {d=r; r=l; vr=vl; l=d-golden*(d-a); vl=value(l);}
      else {a=l; l=r; vl=vr; r=a+golden*(d-a); vr=value(r);}
    }
  }
  return best;
}

template<bool H>
struct Search {
  Point best{};
  Real value=-INFINITY,witness=-INFINITY;
  int iterations=0;
  bool exhausted=false;

  void run(const std::vector<Real>& x,Point p,const Mask& free,Real tol,int cap) {
    bool small=false;
    for (int n=0;n<=cap;++n) {
      const auto f=evaluate<H>(x,p,free,true);
      if (!std::isfinite(f.value)) return;
      witness=std::max(witness,f.value);
      Mask active=free;
      if (p[3]==0 && f.gradient[3]<0) active[3]=false;
      const Point unit{{1,1,std::max(Real(1),std::abs(p[2])),std::max(Real(1),p[3])}};
      Real damping=0;
      Point step{};
      for (int k=0;k<60;++k) {
        step={};
        if (direction(f,active,unit,damping,step) && (p[3]>0 || step[3]>=0)) break;
        if (k==59) return;
        damping=k==0 ? 1e-6 : 4*damping;
      }
      Real norm=0,gain=0,score=0;
      for (int i=0;i<4;++i) if (active[i]) {
        norm=std::max(norm,std::abs(step[i]));
        score=std::max(score,std::abs(f.gradient[i]*unit[i]));
        step[i]*=unit[i];
        gain+=step[i]*f.gradient[i];
      }
      const bool accurate=damping==0 && norm<=tol/8 && score<1e-4;
      if (accurate && small) {
        if (f.value>value) {value=f.value; best=p;}
        return;
      }
      if (n==cap) {exhausted=true; return;}
      ++iterations;
      small=accurate;
      step[0]*=std::exp(p[1]);
      Real fraction=norm>1 ? 1/norm : 1;
      if (step[3]<0) fraction=std::min(fraction,-p[3]/step[3]);
      bool accepted=false;
      for (int k=0;k<48;++k) {
        Point q=p;
        for (int i=0;i<4;++i) if (active[i]) q[i]+=fraction*step[i];
        if (step[3]<0 && fraction==-p[3]/step[3]) q[3]=0;
        const Real v=evaluate<H>(x,q,free,false).value;
        if (std::isfinite(v) && v>=f.value+fraction*gain/1024-
            64*std::numeric_limits<double>::epsilon()*(1+std::abs(f.value))) {
          p=q;
          accepted=true;
          break;
        }
        fraction/=2;
      }
      if (!accepted) return;
    }
  }

  // The median and symmetric quantile pairs identify the skew ratio
  // independently of the tail. The log ratio of two spans then gives
  // an affine equation for the tail. Also probe the nested zero faces.
  void fit(const std::vector<Real>& x,Point p,const Mask& free,Real tol,int cap) {
    const auto quantile=[&](int j) {
      const auto i=(x.size()-1)*j;
      return x[i/8]+(i%8)*(x[(i+7)/8]-x[i/8])/8;
    };
    const Real mid=quantile(4),lo=quantile(2),hi=quantile(6);
    const Real width=hi-lo,outer=quantile(7)-quantile(1);
    const Real z=.6744897501960817,w=1.150349380376008;
    if (free[0]) p[0]=mid;
    if (free[2]) {
      const Real ratio=width>0 ? (hi+lo-2*mid)/(width*(H ? 1 : c)) : 0;
      p[2]=2*std::atanh(std::clamp(ratio,Real(-.95),Real(.95)))/z;
    }
    if (free[3]) {
      const Real d=H ? (w*w-z*z)/2 : std::log1p(w*w)-std::log1p(z*z);
      const Real adjustment=H && p[2]!=0 ? std::sinh(p[2]*w)/std::sinh(p[2]*z) : w/z;
      const Real estimate=width>0 ? std::log(outer/width/adjustment)/d : 0;
      p[3]=estimate>0 && std::isfinite(estimate) ? std::min(estimate,Real(5)) : Real(.2);
    }
    for (int mode=0;mode<4;++mode) {
      Point q=p;
      if (mode==1) {
        if (!free[2] || p[2]==0) continue;
        q[2]=0;
      }
      if (mode==2) {
        if (!free[3]) continue;
        q[3]=0;
      }
      // At k=0 the narrow shoulder is at g*z/2 = -a,
      // a*tanh(a)=1. Match that shoulder to the empirical octile
      // on the compressed side, independently of median skew bias.
      if (mode==3) {
        if (H || !free[0] || !free[2] || std::abs(p[2])<.5 || !(outer>0)) continue;
        q[2]=std::copysign(2*Real(1.199678640257734)/w,p[2]);
        if (free[1]) q[1]=std::log(outer/(2*w))-q[3]*std::log1p(w*w);
        q[0]=quantile(q[2]>0 ? 1 : 7)-std::exp(q[1])*
             forward<false>(-std::copysign(w,q[2]),0,1,q[2],q[3]);
      }
      if (free[1] && mode!=3) {
        const Real span_z=forward<H>(z,0,1,q[2],q[3])-forward<H>(-z,0,1,q[2],q[3]);
        q[1]=width>0 && span_z>0 && std::isfinite(span_z) ? std::log(width/span_z) : 0;
      }
      if constexpr (H) {
        if (q[3]==0 && q[2]!=0) {
          const Real edge=q[2]>0 ? x.front() : x.back();
          if (std::exp(q[1])+q[2]*(edge-q[0])<=0) {
            if (free[0]) q[0]=edge;
            else if (free[1]) q[1]=std::log(-2*q[2]*(edge-q[0]));
            else if (free[2]) q[2]=0;
          }
        }
      }
      run(x,q,free,tol,cap);
    }
  }
};

} } // namespace cppunivariate::g_transform
