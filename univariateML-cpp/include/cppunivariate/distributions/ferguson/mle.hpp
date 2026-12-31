#pragma once
#include "dpqr.hpp"
#include "../../core/span.hpp"
#include "../../core/stop_detail.hpp"
#include <algorithm>
#include <vector>

namespace cppunivariate {
enum class FergusonStatus { Ok, InvalidInput, InvalidArgument, Budget, NumericalFailure };
struct FergusonResult {
  double theta=NAN,logLik=NAN;
  int iterations=0;
  StopDetail stop_detail;
  FergusonStatus status=FergusonStatus::NumericalFailure;
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};
inline FitOutcome outcome(const FergusonResult& r) {return r.decision;}

namespace ferguson_detail {
typedef ExtendedReal Real;
inline double likelihood(span x,double t) {
  const Law law(t);
  Real sum=0;
  for (double v:x) sum+=law.log_density(v);
  return sum;
}

struct Profile {
  Real t,A,B,a,C;
  explicit Profile(double theta):t(theta) {
    const Real c=1/(1-t);
    const Real r=c*c*c*c;
    a=4*c*r;
    A=std::exp(r-1);
    B=A*c;
    C=2*a+c;
  }
};

// On either active side the tent adds A(1-z) to the density, with
// z=B|x-t|. The derivative of that contribution is A(a +/- B - C*z).
// Bound both signs at a cusp and include zero at an activation edge.
// These are numerical pruning tests, without directed rounding.
inline bool may_peak(span x,double lo,double hi,double best) {
  const Profile l(lo),h(hi);
  Real lower=0,upper=0,bound=0;
  for (double v:x) {
    const Real near=std::max({l.t-v,Real(v)-h.t,Real(0)});
    const Real far=std::max(h.t-v,Real(v)-l.t);
    const Real zmin=near*l.B,zmax=far*h.B;
    if (zmin>1) {
      lower+=1/h.t;
      upper+=lo==0 ? Real(INFINITY) : 1/l.t;
      bound+=std::log(h.t/2);
      continue;
    }
    const Real flo=l.t/2+l.A*std::max(Real(0),1-zmax);
    const Real fhi=h.t/2+h.A*(1-zmin);
    bound+=std::log(fhi);
    const Real g=l.a+(v>hi ? l.B : -h.B)-h.C*std::min(Real(1),zmax);
    const Real j=h.a+(v<lo ? -l.B : h.B)-l.C*zmin;
    Real a=g*(g>0 ? l.A : h.A), b=j*(j>0 ? h.A : l.A);
    if (zmax>=1) {a=std::min(a,Real(0));b=std::max(b,Real(0));}
    a+=.5; b+=.5;
    lower+=a<0 ? (flo>0 ? a/flo : -INFINITY) : a/fhi;
    upper+=b>0 ? (flo>0 ? b/flo : INFINITY) : b/fhi;
  }
  const Real guard=1e-12*(x.size()+std::abs(best));
  return bound>=best-guard && lower<=guard && upper>=-guard;
}
} // namespace ferguson_detail

inline FergusonResult ferguson_mle(span x,double theta=NAN,double tol=1e-10,int maxit=512) {
  namespace f=ferguson_detail;
  FergusonResult r;
  const auto fail=[&](FergusonStatus s,OutcomeReason why) {
    r.status=s;
    r.decision=FitOutcome::failure(why);
    return r;
  };
  const bool held=!std::isnan(theta);
  if (held ? !f::valid(theta) : !(tol>0 && std::isfinite(tol) && maxit>0))
    return fail(FergusonStatus::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(FergusonStatus::InvalidInput,OutcomeReason::InvalidInput);
  bool endpoints=true;
  for (double v:x) {
    if (!(std::abs(v)<=1) || (theta==0 && std::abs(v)==1))
      return fail(FergusonStatus::InvalidInput,OutcomeReason::InvalidInput);
    endpoints=endpoints && std::abs(v)==1;
  }
  const auto done=[&](double t,bool certified) {
    r.theta=t;
    r.logLik=f::likelihood(x,t);
    if (!std::isfinite(r.logLik)) return r;
    r.status=FergusonStatus::Ok;
    r.decision=certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
    return r;
  };
  if (held || endpoints) return done(held ? theta : 1,true);

  // On [.6,1) a tent is narrower than half a binary64 spacing.
  // Only one distinct datum can be inside. The two one-sided slopes
  // dominate the entire background score, so only centres can win.
  std::vector<double> knots;
  for (double v:x) if (v>0 && v<1) knots.push_back(v);
  std::sort(knots.begin(),knots.end());
  double at=1,best=-double(x.size())*f::log2,runner=-INFINITY;
  const auto offer=[&](double t,double value) {
    if (t==at) return;
    if (value>best) {runner=best;best=value;at=t;}
    else if (value>runner) runner=value;
  };
  const auto cut=std::lower_bound(knots.begin(),knots.end(),.6);
  for (auto i=cut;i!=knots.end();) {
    const auto j=std::upper_bound(i,knots.end(),*i);
    const auto hits=static_cast<std::size_t>(j-i);
    const f::Law law(*i);
    offer(*i,hits*law.log_density(*i)+(x.size()-hits)*(std::log(*i)-f::log2));
    i=j;
  }
  // A loose analytic envelope on [0,.6]. Only assert uniqueness when
  // the spike clears this envelope and every competing centre by a
  // conservative rounding margin.
  const double margin=1e-12*(x.size()+std::abs(best));
  if (at<1 && best>std::max(39.*x.size(),runner)+margin &&
      double(x.size())<=0x1p53) return done(at,true);

  if (tol<1e-13) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-13;
    return fail(FergusonStatus::NumericalFailure,OutcomeReason::Tolerance);
  }
  const auto score=[&](double t){offer(t,f::likelihood(x,t));};
  score(0);
  score(.6);
  struct Interval {double lo,hi;};
  std::vector<Interval> pending{{0,.6}};
  const int cap=64*std::min(maxit,100000);
  while (!pending.empty()) {
    if (++r.iterations>cap) {
      r.status=FergusonStatus::Budget;
      r.decision=FitOutcome::budget();
      return r;
    }
    const auto cell=pending.back();
    pending.pop_back();
    const double l=cell.lo,h=cell.hi,mid=(l+h)/2;
    if (!f::may_peak(x,l,h,best)) continue;
    if (mid==l || mid==h || h-l<std::min(tol,1e-11)*mid/8) {
      // An unresolved cusp may be much narrower than this interval.
      // Score actual data values before comparing smooth candidates.
      auto it=std::lower_bound(knots.begin(),cut,l);
      while (it!=cut && *it<=h) {
        score(*it);
        it=std::upper_bound(it,cut,*it);
      }
      score(mid);
      continue;
    }
    pending.push_back({l,mid});
    pending.push_back({mid,h});
  }
  return done(at,false);
}
} // namespace cppunivariate
