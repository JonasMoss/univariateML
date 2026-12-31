// Natural exponential family on the log scale. The sufficient
// statistics have a positive definite covariance at every interior
// point. See the dossier for the two one-sided score tests.
#pragma once
#include "dpqr.hpp"
#include "../gamma/mle.hpp"
#include "../invgamma/dpqr.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"

namespace cppunivariate {

enum class GigStatus {
  Ok, InvalidInput, InvalidArgument, Unbounded, GammaLimit, InvGammaLimit,
  IterationFailure, NumericalFailure, Unresolved
};

struct GigResult {
  double lambda=NAN, chi=NAN, psi=NAN, logLik=NAN;
  int iterations=0;
  GigStatus status=GigStatus::NumericalFailure;
  StopDetail stop_detail;
};

inline FitOutcome outcome(const GigResult& fit) {
  switch (fit.status) {
    case GigStatus::Ok: return FitOutcome::singleton(true);
    case GigStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case GigStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case GigStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case GigStatus::GammaLimit:
    case GigStatus::InvGammaLimit: return FitOutcome::limit(true);
    case GigStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case GigStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case GigStatus::NumericalFailure:
      if (fit.stop_detail.accuracy_stop==AccuracyStop::Tolerance)
        return FitOutcome::failure(OutcomeReason::Tolerance);
      if (fit.stop_detail.accuracy_stop==AccuracyStop::Conditioning)
        return FitOutcome::failure(OutcomeReason::Conditioning);
      return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return FitOutcome::failure(OutcomeReason::Evaluation);
}

namespace gig_detail {

typedef std::array<Real,3> Point;
typedef std::array<Point,3> Matrix;
typedef std::array<bool,3> Mask;

struct Sum {
  Real value=0, correction=0;
  void add(Real x) {
    const Real y=x-correction, next=value+y;
    correction=(next-value)-y;
    value=next;
  }
};

struct Sample {
  Real unit=1, mean=0, inverse=0, direct=0;
  Sample(span x, bool constant) {
    if (constant) {
      unit=x[0];
      direct=inverse=1;
      return;
    }
    Sum logs, scaled, reciprocal, centered;
    for (double v:x) logs.add(std::log(Real(v)));
    unit=std::exp(logs.value/x.size());
    for (double v:x) {
      const Real t=v/unit;
      centered.add(std::log(t));
      scaled.add(t);
      reciprocal.add(1/t);
    }
    direct=scaled.value/x.size();
    inverse=reciprocal.value/x.size();
    mean=centered.value/x.size();
  }
};

// At inverse rate zero, fit an ordinary gamma in X/unit. Its inward
// score is rate/(shape-1) - mean(unit/X), infinite for shape <= 1.
// Reflection interchanges the rates and negates lambda.
inline bool face(span x, const Sample& s, const Point& p, bool reflect, int cap,
                 GigResult& r) {
  if (!std::isnan(p[reflect ? 2 : 1])) return false;
  const Real A=reflect ? s.inverse : s.direct, B=reflect ? s.direct : s.inverse;
  const Real m=reflect ? -s.mean : s.mean;
  Real k=reflect ? -p[0] : p[0], b=p[reflect ? 1 : 2];
  const bool fk=std::isnan(k), fb=std::isnan(b);
  if (!fk && k<=1) return false;
  if (fk) {
    const Real gap=std::log(A)-m;
    if (fb && !(gap>0)) {
      r.status=GigStatus::Unresolved;
      return true;
    }
    // Both conditional shape equations are strictly decreasing.
    const auto score = [&](Real shape) {
      return fb ? gamma_detail::log_minus_digamma(shape)-gap :
                  m+std::log(b)-special::digamma(shape);
    };
    if (score(1)<=0) return false;
    Real lo=1, hi=2;
    for (int i=0; i<cap; ++i) {
      ++r.iterations;
      if (score(hi)>0) {lo=hi; hi*=2; continue;}
      if (hi-lo<=1e-14*lo) break;
      const Real mid=(lo+hi)/2;
      if (score(mid)>0) lo=mid;
      else hi=mid;
    }
    if (!(std::isfinite(hi) && hi-lo<=1e-14*lo && score(hi)<=0)) {
      r.status=GigStatus::IterationFailure;
      return true;
    }
    k=(lo+hi)/2;
  }
  if (fb) b=k/A;
  const Real ratio=(k-1)*B/b;
  if (!std::isfinite(ratio) || ((fk || fb) && std::abs(ratio-1)<1e-12)) {
    r.status=GigStatus::Unresolved;
    return true;
  }
  if (ratio<1) return false;
  const double second = reflect ? b*s.unit : s.unit/b;
  const double shape=k;
  Real ll=0;
  for (double v:x)
    ll+=reflect ? distributions::dinvgamma(v,shape,second,true) :
                  distributions::dgamma(v,shape,second,true);
  r.stop_detail=limit_detail({shape,second},ll,reflect ? StopModel::InvGamma : StopModel::Gamma);
  if (!r.stop_detail.candidates.empty()) r.status=reflect ? GigStatus::InvGammaLimit : GigStatus::GammaLimit;
  return true;
}

struct Evaluation {
  Point score{};
  Matrix information{};
  Real value=-INFINITY;
};

// Shift sufficient statistics to the mode before taking products.
// The slope is the empirical minus model mean, and the negative
// Hessian is exactly the model covariance, including for every mask.
inline Evaluation evaluate(const Sample& s, const Point& p) {
  const Kernel k(p[0],std::log(p[1]),std::log(p[2]));
  const Real m=k.mode, a=std::exp(-m), b=std::exp(m);
  Point moment{};
  Matrix second{};
  Real total=0;
  for (bool left : {true,false}) {
    auto collect = [&](Real u, Real weight) {
      if (weight==0) return;
      const Real t=left ? -u : u;
      const Point z{{t,-a*std::expm1(-t),-b*std::expm1(t)}};
      total+=weight;
      for (int j=0; j<3; ++j) {
        moment[j]+=weight*z[j];
        for (int l=0; l<=j; ++l) second[j][l]+=weight*z[j]*z[l];
      }
    };
    k.side(left).visit(collect,2);
  }
  Evaluation result;
  const Point data{{s.mean-m,a-s.inverse,b-s.direct}};
  result.value=-std::log(total);
  for (int i=0; i<3; ++i) {
    result.value+=p[i]*data[i];
    result.score[i]=data[i]-moment[i]/total;
    for (int j=0; j<=i; ++j)
      result.information[i][j]=second[i][j]/total-(moment[i]/total)*(moment[j]/total);
  }
  return result;
}

inline bool direction(const Evaluation& f, const Mask& free, Point& step) {
  Matrix L{};
  for (int i=0; i<3; ++i) if (free[i]) {
    for (int j=0; j<=i; ++j) if (free[j]) {
      Real v=f.information[i][j];
      for (int h=0; h<j; ++h) v-=L[i][h]*L[j][h];
      if (i==j) {
        if (!(v>0 && std::isfinite(v))) return false;
        L[i][i]=std::sqrt(v);
      } else L[i][j]=v/L[j][j];
    }
    Real v=f.score[i];
    for (int j=0; j<i; ++j) v-=step[j]*L[i][j];
    step[i]=v/L[i][i];
  }
  for (int i=2; i>=0; --i) if (free[i]) {
    Real v=step[i];
    for (int j=i+1; j<3; ++j) v-=step[j]*L[j][i];
    step[i]=v/L[i][i];
    if (!std::isfinite(step[i])) return false;
  }
  return true;
}

// Propagate rounding in each sufficient statistic through the inverse
// information. Near concentration, a small score alone can be misleading.
inline Real conditioning(const Evaluation& at, const Sample& s, const Point& p,
                         const Mask& free) {
  const Point scale{{1,s.inverse,s.direct}};
  Point error{};
  for (int j=0; j<3; ++j) if (free[j]) {
    Evaluation e=at;
    e.score={};
    e.score[j]=8*std::numeric_limits<Real>::epsilon()*scale[j]
              +std::numeric_limits<double>::epsilon()*std::sqrt(at.information[j][j]);
    Point step{};
    if (!direction(e,free,step)) return INFINITY;
    for (int i=0; i<3; ++i) error[i]+=std::abs(step[i]);
  }
  return std::max({error[0]/std::max(Real(1),std::abs(p[0])),error[1]/p[1],error[2]/p[2]});
}

inline Point start(const Sample& s, Point p, const Mask& free) {
  // At the geometric mean, match the mode of log X and use the sum
  // of the two exponential losses for the local curvature scale.
  const Real h=1/std::max(Real(1e-8),s.direct+s.inverse-2);
  if (free[1] && free[2]) {
    const Real k=free[0] ? 0 : p[0];
    p[1]=h/2+std::max(Real(0),-k);
    p[2]=h/2+std::max(Real(0), k);
  } else {
    if (free[1]) p[1]=free[0] ? h/2 : std::max(h/2,p[2]-p[0]);
    if (free[2]) p[2]=free[0] ? h/2 : std::max(h/2,p[1]+p[0]);
  }
  if (free[0]) p[0]=p[2]-p[1];
  return p;
}

inline bool solve(const Sample& s, Point& p, const Mask& free, double tol, int cap,
                  GigResult& r) {
  p=start(s,p,free);
  auto at=evaluate(s,p);
  bool small=false;
  for (int i=0; i<=cap; ++i) {
    Point step{};
    if (!std::isfinite(at.value) || !direction(at,free,step)) return false;
    Real error=0, gain=0, scale=1;
    for (int j=0; j<3; ++j) if (free[j]) {
      const Real unit=j==0 ? std::max(Real(1),std::abs(p[0])) : p[j];
      error=std::max(error,std::abs(step[j])/unit);
      gain+=step[j]*at.score[j];
      if (j && step[j]<0) scale=std::min(scale,-Real(.9)*p[j]/step[j]);
    }
    const bool accurate=error<=std::min(tol,1e-10)/16;
    if (accurate && small) {
      const Real bound=conditioning(at,s,p,free);
      if (!std::isfinite(double(bound))) return false;
      r.stop_detail.conditioning_bound=bound;
      return true;
    }
    if (i==cap) break;
    ++r.iterations;
    small=accurate;
    bool accepted=false;
    for (int j=0; j<cap; ++j) {
      Point q=p;
      for (int h=0; h<3; ++h) q[h]+=scale*step[h];
      const auto next=evaluate(s,q);
      if (std::isfinite(next.value) && next.value>=at.value+scale*gain/1024-
          32*std::numeric_limits<double>::epsilon()*(1+std::abs(at.value))) {
        at=next;
        p=q;
        accepted=true;
        break;
      }
      scale/=2;
    }
    if (!accepted) return false;
  }
  r.status=GigStatus::IterationFailure;
  return false;
}

} // namespace gig_detail

inline GigResult gig_mle(span x, double lambda=NAN, double chi=NAN, double psi=NAN,
                         double tol=1e-10, int maxit=200) {
  namespace g=gig_detail;
  GigResult r;
  const auto fail=[&](GigStatus status) { r.status=status; return r; };
  const g::Mask free{{std::isnan(lambda),std::isnan(chi),std::isnan(psi)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(lambda) || std::isinf(chi) || std::isinf(psi) || chi<=0 || psi<=0 ||
      (count && !(tol>0 && std::isfinite(tol) && maxit>0))) return fail(GigStatus::InvalidArgument);
  if (x.empty()) return fail(GigStatus::InvalidInput);
  bool constant=true;
  for (double v:x) {
    if (!(v>0 && std::isfinite(v))) return fail(GigStatus::InvalidInput);
    if (v!=x[0]) constant=false;
  }
  if (constant && count>=2) return fail(GigStatus::Unbounded);
  const int cap=static_cast<int>(solver_budget(maxit));
  r.lambda=lambda;
  r.chi=chi;
  r.psi=psi;
  if (count) {
    const g::Sample s(x,constant);
    g::Point p{{lambda,(chi/s.unit)/2,(psi*s.unit)/2}};
    if (!(s.inverse>0 && s.direct>0 && std::isfinite(s.direct+s.inverse+s.mean))) return r;
    for (int i=1; i<=2; ++i)
      if (!free[i] && !(p[i]>0 && std::isfinite(p[i]))) return r;
    if (g::face(x,s,p,false,cap,r) || g::face(x,s,p,true,cap,r)) return r;
    if (!g::solve(s,p,free,std::max(tol,1e-12),cap,r)) return r;
    if (free[0]) r.lambda=p[0];
    if (free[1]) r.chi=2*p[1]*s.unit;
    if (free[2]) r.psi=2*p[2]/s.unit;
    if (!g::valid(r.lambda,r.chi,r.psi)) return r;
  }
  const auto k=g::kernel(r.lambda,r.chi,r.psi);
  const auto z=std::log(k.normalizer());
  ExtendedReal total=0;
  for (double v:x) {
    const auto y=std::log(ExtendedReal(v));
    total-=y+z+k.loss(g::displacement(y-k.mode,v,r.lambda,r.chi,r.psi));
  }
  r.logLik=total;
  if (!std::isfinite(r.logLik)) return r;
  if (count) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{r.lambda,r.chi,r.psi},
        {free[0] ? std::max(1.,std::abs(r.lambda)) : 0,free[1] ? r.chi : 0,free[2] ? r.psi : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None) return r;
  }
  r.status=GigStatus::Ok;
  return r;
}
} // namespace cppunivariate
