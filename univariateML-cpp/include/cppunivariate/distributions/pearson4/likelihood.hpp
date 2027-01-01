#pragma once
#include "../../core/libm.hpp"
#include "kernel.hpp"
#include <algorithm>
#include <vector>

namespace cppunivariate { namespace pearson4_detail {
typedef std::array<Real,4> Point;
typedef std::array<Point,4> Matrix;
typedef std::array<bool,4> Mask;
struct Evaluation {
  Real value=-INFINITY;
  Point score{};
  Matrix info{};
};

// Differentiate the mean log likelihood in (location, log scale, m, nu).
// At fixed location and scale this is a full exponential family in (m,nu).
inline Evaluation evaluate(const std::vector<Real>& y,const Point& p,bool derivatives) {
  Evaluation f;
  const Real s=std::exp(p[1]),m=p[2],nu=p[3];
  if (!(s>0 && std::isfinite(s) && m>.5 && std::isfinite(m) && std::isfinite(nu))) return f;
  const Kernel kernel(m,nu);
  Real sum=0;
  const Real n=y.size();
  for (Real v:y) {
    const Real z=(v-p[0])/s;
    sum+=kernel.logratio(z);
    if (!derivatives) continue;
    const Real w=1/(1+z*z), h=(2*m*z+nu)*w, dh=2*(m-z*h)*w;
    f.score[0]+=h/s;
    f.score[1]+=z*h-1;
    f.score[2]-=2*log_radius(z);
    f.score[3]-=std::atan(z);
    f.info[0][0]+=dh/(s*s);
    f.info[1][0]+=(h+z*dh)/s;
    f.info[1][1]+=z*(h+z*dh);
    f.info[2][0]-=2*z*w/s;
    f.info[2][1]-=2*z*z*w;
    f.info[3][0]-=w/s;
    f.info[3][1]-=z*w;
  }
  f.value=kernel.peak-p[1]+sum/n;
  if (derivatives) {
    for (int i=0;i<4;++i) {
      f.score[i]/=n;
      for (int j=0;j<=i;++j) f.info[i][j]/=n;
    }
    const auto a=psi({m,nu/2}), b=psi({2*m-1,0});
    f.score[2]+=2*(log2p+a.first.real()-b.first.real());
    f.score[3]-=a.first.imag();
    f.info[2][2]=4*b.second.real()-2*a.second.real();
    f.info[3][2]=a.second.imag();
    f.info[3][3]=a.second.real()/2;
  }
  return f;
}

// Cholesky in local units for the active coordinates. Damping may
// guide a search but cannot pass the final positive curvature check.
inline bool correction(const Evaluation& f,const Point& scale,const Mask& free,
                       Real damping,Point& step) {
  Matrix l{};
  for (int i=0;i<4;++i) if (free[i]) {
    for (int j=0;j<=i;++j) if (free[j]) {
      Real v=f.info[i][j]*scale[i]*scale[j];
      if (i==j) v+=damping;
      for (int k=0;k<j;++k) v-=l[i][k]*l[j][k];
      if (i==j) {
        if (!(v>0 && std::isfinite(v))) return false;
        l[i][i]=std::sqrt(v);
      } else l[i][j]=v/l[j][j];
    }
    Real v=f.score[i]*scale[i];
    for (int j=0;j<i;++j) v-=l[i][j]*step[j];
    step[i]=v/l[i][i];
  }
  for (int i=3;i>=0;--i) if (free[i]) {
    Real v=step[i];
    for (int j=i+1;j<4;++j) v-=l[j][i]*step[j];
    step[i]=v/l[i][i];
    if (!std::isfinite(step[i])) return false;
  }
  return true;
}

struct Search {
  Point best{};
  Real value=-INFINITY, witness=-INFINITY;
  int iterations=0;
  bool exhausted=false;

  void run(const std::vector<Real>& x,Point p,const Mask& mask,double tol,int cap) {
    const bool restricted=mask[0] && mask[1] && mask[2];
    bool small=false;
    for (int n=0;n<=cap;++n) {
      const auto f=evaluate(x,p,true);
      if (!std::isfinite(f.value)) return;
      witness=std::max(witness,f.value);
      Mask free=mask;
      if (restricted && p[2]==1 && f.score[2]<=0) free[2]=false;
      const Point scale{{std::exp(p[1]),1,p[2]-Real(.5),std::max(Real(1),std::abs(p[3]))}};
      Point step{};
      Real damping=0;
      for (int k=0;k<48;++k) {
        step={};
        if (correction(f,scale,free,damping,step) &&
            (!restricted || p[2]>1 || step[2]>=0)) break;
        if (k==47) return;
        damping=damping==0 ? 1e-6 : 4*damping;
      }
      Real norm=0,gain=0;
      for (int j=0;j<4;++j) if (free[j]) {
        norm=std::max(norm,std::abs(step[j]));
        step[j]*=scale[j];
        gain+=step[j]*f.score[j];
      }
      const bool accurate=damping==0 && norm<=std::min(tol,1e-10)/8;
      if (accurate && small) {
        if (f.value>value) {best=p; value=f.value;}
        return;
      }
      if (n==cap) {exhausted=true; return;}
      ++iterations;
      small=accurate;
      Real fraction=norm>2 ? 2/norm : 1;
      if (free[2] && step[2]<0) {
        if (restricted) fraction=std::min(fraction,(p[2]-1)/(-step[2]));
        else fraction=std::min(fraction,(p[2]-Real(.5))/(-2*step[2]));
      }
      bool accepted=false;
      for (int j=0;j<48;++j) {
        Point next=p;
        for (int i=0;i<4;++i) if (free[i]) next[i]+=fraction*step[i];
        if (restricted && next[2]<1) next[2]=1;
        const Real v=evaluate(x,next,false).value;
        if (std::isfinite(v) && v>=f.value+fraction*gain/1024
                 -64*std::numeric_limits<Real>::epsilon()*(1+std::abs(f.value))) {
          p=next;
          accepted=true;
          break;
        }
        fraction/=2;
      }
      if (!accepted) return;
    }
  }
};

// At fixed threshold and shape a the inverse-gamma scale is
// a/mean(1/y). These limits supply witnesses against a local solution.
inline Real inverse_gamma(const std::vector<Real>& y,Real threshold,int side,
                          bool shape_free,Real a,Real lower) {
  Real inv=0,logs=0;
  for (Real t:y) {
    const Real d=side*(t-threshold);
    if (!(d>0)) return -INFINITY;
    inv+=1/d;
    logs+=std::log(d);
  }
  inv/=y.size();
  logs/=y.size();
  const Real gap=std::log(inv)+logs;
  if (shape_free) {
    if (!(gap>0)) return -INFINITY;
    a=std::max(lower,Real(.5)/gap);
    for (int j=0;j<10;++j) {
      const auto v=psi({a,0});
      const Real delta=(std::log(a)-v.first.real()-gap)/(v.second.real()-1/a);
      a=std::max(lower,std::max(a/2,a+delta));
    }
  }
  if (a>1e6) return std::log(a/(2*pi4))/2-logs-a*gap-stirling(a);
  return a*(std::log(a)-1-gap)-libm::lgamma(a)-logs;
}

} } // namespace cppunivariate::pearson4_detail
