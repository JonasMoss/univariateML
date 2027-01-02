// Scores and observed curvature from the conditional GIG law.
// The derivatives of a log partition are means and covariances.
#pragma once
#include "dpqr.hpp"
#include "../../core/span.hpp"
#include <vector>

namespace cppunivariate { namespace gh_detail {

typedef std::array<Real,5> Point;
typedef std::array<Point,5> Matrix;
typedef std::array<bool,5> Mask;
typedef std::array<Real,3> Triple;

struct Moments {
  Real mass=0;
  Triple mean{};
  std::array<Triple,3> cov{};

  // Gamma face. At a zero residual the inverse moment enters
  // only the location curvature, with zero inverse Jacobian.
  Moments(Real shape,Real rate) {
    mean[0]=special::digamma(shape)-std::log(rate);
    mean[1]=-shape/(2*rate);
    if (shape>1) mean[2]=-rate/(2*(shape-1));
    cov[0][0]=special::trigamma(shape);
    cov[0][1]=cov[1][0]=-1/(2*rate);
    cov[1][1]=shape/(4*rate*rate);
  }

  // Natural coordinates (order, direct coefficient, inverse coefficient).
  // Subtract the values at the log mode before forming second moments.
  explicit Moments(const gig_detail::Kernel& k) {
    const Triple center{{k.mode,-std::exp(k.mode)/2,-std::exp(-k.mode)/2}};
    for (bool left : {false,true}) {
      auto visit=[&](Real u,Real w) {
        if (w==0) return;
        const Real t=left ? -u : u;
        const Triple z{{t,center[1]*std::expm1(t),center[2]*std::expm1(-t)}};
        mass+=w;
        for (int i=0;i<3;++i) {
          mean[i]+=w*z[i];
          for (int j=0;j<=i;++j) cov[i][j]+=w*z[i]*z[j];
        }
      };
      k.side(left).visit(visit,2);
    }
    for (auto& m:mean) m/=mass;
    for (int i=0;i<3;++i)
      for (int j=0;j<=i;++j)
        cov[j][i]=cov[i][j]=cov[i][j]/mass-mean[i]*mean[j];
    for (int i=0;i<3;++i) mean[i]+=center[i];
  }
};

struct Evaluation {
  Real value=0;
  Point score{};
  Matrix hessian{};

  // The prior uses (lambda, alpha^2-beta^2, delta^2).
  // A posterior uses (lambda-1/2, alpha^2, delta^2+(x-mu)^2).
  void add(const Moments& m,const Point& p,Real y,Real weight,bool prior) {
    const Point jac{{1,2*p[1],prior ? -2*p[2] : 0,2*p[3],prior ? 0 : -2*y}};
    constexpr std::array<int,5> index{{0,1,1,2,2}};
    const Point second{{0,2,prior ? -2. : 0.,2,prior ? 0. : 2.}};
    for (int i=0;i<5;++i) {
      const Real g=weight*m.mean[index[i]];
      score[i]+=jac[i]*g;
      hessian[i][i]+=second[i]*g;
      for (int j=0;j<5;++j)
        hessian[i][j]+=weight*jac[i]*jac[j]*m.cov[index[i]][index[j]];
    }
  }
};

inline bool interior(const Point& p,bool gamma_face=false) {
  for (Real v:p) if (!std::isfinite(v)) return false;
  return p[1]>std::abs(p[2]) && (gamma_face ? p[3]==0 && p[0]>0 : p[3]>0);
}

inline Evaluation evaluate(const std::vector<Real>& x,const Point& p,const Mask& free) {
  const Law law(p[0],p[1],p[2],p[3]);
  const bool gamma_face=p[3]==0;
  const Moments prior=gamma_face ? Moments(p[0],(p[1]-p[2])*(p[1]+p[2])/2)
                                  : Moments(law.prior);
  Evaluation result;
  result.add(prior,p,0,-Real(x.size()),true);
  for (Real v:x) {
    const Real y=v-p[4];
    if (gamma_face && y==0) {
      if (p[0]<=.5 || (free[4] && p[0]<=1.5)) {
        result.value=-INFINITY;
        return result;
      }
      result.value+=law.log_density(0);
      result.add(Moments(p[0]-.5,p[1]*p[1]/2),p,0,1,false);
    } else {
      const auto post=law.tilted(y,p[0]-.5);
      const Moments moments(post);
      const Real sd=std::exp(post.mode/2), z=y/sd-p[2]*sd;
      result.value+=std::log(moments.mass/(gamma_face ? law.normalizer : prior.mass))-half_log_tau-post.mode/2
          -law.prior.loss(post.mode-law.prior.mode)-(z/2)*z;
      result.add(moments,p,y,1,false);
    }
    result.score[2]+=y;
    result.score[4]-=p[2];
    result.hessian[2][4]-=1;
    result.hessian[4][2]-=1;
  }
  result.value/=x.size();
  for (int i=0;i<5;++i) {
    result.score[i]=free[i] ? result.score[i]/x.size() : 0;
    for (int j=0;j<5;++j)
      result.hessian[i][j]=free[i] && free[j] ? result.hessian[i][j]/x.size() : 0;
  }
  return result;
}

inline Real loglik(const std::vector<Real>& x,const Point& p,bool gamma_face=false) {
  if (!interior(p,gamma_face)) return -INFINITY;
  const Law law(p[0],p[1],p[2],p[3]);
  Real value=0;
  for (Real v:x) value+=law.log_density(v-p[4]);
  return value/x.size();
}

// Cholesky of the negative Hessian in local units. The diagonal
// shift is used for searching only. Accuracy requires zero shift.
inline bool correction(const Evaluation& f,const Point& scale,const Mask& free,
                       Real shift,Point& step) {
  Matrix l{};
  for (int i=0;i<5;++i) {
    if (!free[i]) continue;
    for (int j=0;j<=i;++j) if (free[j]) {
      Real v=-f.hessian[i][j]*scale[i]*scale[j];
      if (i==j) v+=shift;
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
  for (int i=4;i>=0;--i) if (free[i]) {
    Real v=step[i];
    for (int j=i+1;j<5;++j) v-=l[j][i]*step[j];
    step[i]=v/l[i][i];
    if (!std::isfinite(step[i])) return false;
  }
  return true;
}

// Mean and standard deviation of finite data. A power of two keeps the
// squares within range without rounding.
struct SampleScale {
  Real center=0, sd=0;
  int exponent=0;
  Real scaled_center=0, scaled_sd=0;
  Real standardize(double v) const {
    return (std::scalbn(Real(v),-exponent)-scaled_center)/scaled_sd;
  }
};

inline SampleScale sample_scale(span x) {
  SampleScale r;
  double top=0;
  for (double v:x) top=std::max(top,std::abs(v));
  if (top>0) r.exponent=std::ilogb(top)+1;
  Real sum=0;
  std::size_t n=0;
  for (double v:x) {
    const Real u=std::scalbn(Real(v),-r.exponent), diff=u-r.scaled_center;
    r.scaled_center+=diff/(++n);
    sum+=diff*(u-r.scaled_center);
  }
  r.scaled_sd=std::sqrt(sum/n);
  r.center=std::scalbn(r.scaled_center,r.exponent);
  r.sd=std::scalbn(r.scaled_sd,r.exponent);
  return r;
}

struct Search {
  Point best{};
  Real value=-INFINITY, witness=-INFINITY;
  int iterations=0;
  bool exhausted=false;

  void run(const std::vector<Real>& x,Point p,const Mask& free,double tol,int cap) {
    const bool gamma_face=p[3]==0;
    bool small=false;
    for (int n=0;n<=cap;++n) {
      const auto f=evaluate(x,p,free);
      if (!std::isfinite(f.value)) return;
      witness=std::max(witness,f.value);
      const Point scale{{std::max(Real(1),std::abs(p[0])),p[1],
          std::max(Real(1),std::abs(p[2])),p[3],gamma_face ? 1 : p[3]}};
      Real shift=0;
      Point step{};
      for (int i=0;i<40;++i) {
        step={};
        if (correction(f,scale,free,shift,step)) break;
        if (i==39) return;
        shift=shift==0 ? 1e-5 : 4*shift;
      }
      Real norm=0,gain=0;
      for (int i=0;i<5;++i) {
        norm=std::max(norm,std::abs(step[i]));
        step[i]*=scale[i];
        gain+=step[i]*f.score[i];
      }
      const bool accurate=shift==0 && norm<=std::min(tol,1e-10)/8;
      if (accurate && small) {
        if (f.value>value) {best=p; value=f.value;}
        return;
      }
      if (n==cap) {exhausted=true;return;}
      small=accurate;
      ++iterations;
      Real fraction=norm>2 ? 2/norm : 1;
      bool accepted=false;
      for (int j=0;j<std::min(cap,60);++j) {
        Point q=p;
        for (int i=0;i<5;++i) q[i]+=fraction*step[i];
        const Real v=loglik(x,q,gamma_face);
        if (std::isfinite(v) && v>=f.value+fraction*gain/1024
                 -64*std::numeric_limits<double>::epsilon()*(1+std::abs(f.value))) {
          accepted=true;
          p=q;
          break;
        }
        fraction/=2;
      }
      if (!accepted) return;
      // Once the radial scale has disappeared from all squared
      // distances, a smaller positive value cannot resolve the face.
      if (free[3] && p[3]<1e-8 && p[3]*p[3]<std::numeric_limits<double>::epsilon()) {
        bool near=false;
        for (Real v:x) if (std::abs(v-p[4])<1e8*p[3]) near=true;
        if (!near) return;
      }
    }
  }
};

} } // namespace cppunivariate::gh_detail
