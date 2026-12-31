// The fourth coordinate is delta itself, so the two shape parameters
// retain their joint concavity. Only sigma is optimized in log units.
#pragma once
#include "dpqr.hpp"
#include <array>
#include <vector>

namespace cppunivariate { namespace sas_detail {

typedef std::array<Real,4> Point;
typedef std::array<Point,4> Matrix;
typedef std::array<bool,4> Mask;

struct Evaluation {
  Real value=0;
  Point score{};
  Matrix info{};
};

// y=x-mu, h=hypot(y,sigma), a=asinh(y/sigma), u=delta*a-epsilon.
// The log kernel has derivative -sinh(u)^2 tanh(u) and negative
// second derivative sinh(u)^2 (2+sech(u)^2).
inline Evaluation evaluate(const std::vector<Real>& x,const Point& p,bool derivatives) {
  Evaluation f;
  const Real sigma=std::exp(p[1]),delta=p[3];
  if (!(sigma>0 && delta>0 && std::isfinite(sigma) && std::isfinite(delta))) {
    f.value=-INFINITY;
    return f;
  }
  for (Real v:x) {
    const Real y=v-p[0], h=std::hypot(y,sigma);
    const Real a=std::asinh(y/sigma), u=delta*a-p[2], z=std::sinh(u);
    f.value+=log_kernel(z)-std::log(h);
    if (!derivatives) continue;
    const Real inv=1/h, r=y/h, c=sigma/h, cc=c*c;
    const Real g=-z*z*std::tanh(u), w=z*z*(2+1/(1+z*z));
    const Point jac{{-delta*inv,-delta*r,-1,a}};
    for (int i=0;i<4;++i) {
      f.score[i]+=g*jac[i];
      for (int j=0;j<=i;++j) f.info[i][j]+=w*jac[i]*jac[j];
    }
    // Add curvature of log h and subtract g times curvature of u.
    f.score[0]+=r*inv;
    f.score[1]-=cc;
    f.info[0][0]+=(cc-r*r+g*delta*r)*inv*inv;
    f.info[1][0]+=(2*r-g*delta)*cc*inv;
    f.info[1][1]+=(2*r-g*delta)*cc*r;
    f.info[3][0]+=g*inv;
    f.info[3][1]+=g*r;
  }
  f.value=f.value/x.size()+std::log(delta)-half_log_tau;
  if (derivatives) {
    for (int i=0;i<4;++i) {
      f.score[i]/=x.size();
      for (int j=0;j<=i;++j) f.info[i][j]/=x.size();
    }
    f.score[3]+=1/delta;
    f.info[3][3]+=1/(delta*delta);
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

  void run(const std::vector<Real>& x,Point p,const Mask& free,double tol,int cap) {
    bool small=false;
    for (int n=0;n<=cap;++n) {
      const auto f=evaluate(x,p,true);
      if (!std::isfinite(f.value)) return;
      witness=std::max(witness,f.value);
      const Point scale{{std::exp(p[1]),1,1,p[3]}};
      Point step{};
      Real damping=0;
      for (int k=0;k<48;++k) {
        step={};
        if (correction(f,scale,free,damping,step)) break;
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
      bool accepted=false;
      for (int j=0;j<48;++j) {
        Point next=p;
        for (int i=0;i<4;++i) if (free[i]) next[i]+=fraction*step[i];
        const Real v=evaluate(x,next,false).value;
        if (std::isfinite(v) && v>=f.value+fraction*gain/1024
                 -64*std::numeric_limits<double>::epsilon()*(1+std::abs(f.value))) {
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

} } // namespace cppunivariate::sas_detail
