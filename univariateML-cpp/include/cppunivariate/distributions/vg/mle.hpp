#pragma once
#include "dpqr.hpp"
#include "../gh/likelihood.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"

namespace cppunivariate {

enum class VgStatus {
  Ok, Unbounded, InvalidInput, InvalidArgument, Unresolved,
  IterationFailure, NumericalFailure, Budget
};

struct VgResult {
  double lambda=NAN, alpha=NAN, beta=NAN, mu=NAN, logLik=NAN;
  int iterations=0;
  VgStatus status=VgStatus::NumericalFailure;
  StopDetail stop_detail;
  MaximizerSet maximizers{};
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};

inline FitOutcome outcome(const VgResult& result) { return result.decision; }

namespace vg_detail {

// The location maximum at index one is the empirical quantile set
// at (alpha-beta)/(2 alpha). Compare ranks before taking a quotient.
inline std::pair<double,double> locations(span x,double a,double b) {
  std::vector<double> data(x.begin(),x.end());
  std::sort(data.begin(),data.end());
  namespace tw=special::three_word;
  const double n=data.size();
  int e;
  const double u=std::frexp(a,&e), v=std::ldexp(b,-e);
  for (std::size_t i=1;i<data.size();++i) {
    const auto slope=tw::add(tw::multiply({2.*i-n},{u}),tw::multiply({n},{v}));
    if (slope.high>0) return {data[i-1],data[i-1]};
    if (slope.high==0) {
      if (b!=0 && v==0) {
        const double point=b>0 ? data[i-1] : data[i];
        return {point,point};
      }
      return {data[i-1],data[i]};
    }
  }
  return {data.back(),data.back()};
}

// The beta score is mean(x-mu) - 2 lambda beta/(alpha^2-beta^2).
inline Real tilt(Real y,Real l,Real a) {
  const Real u=y*a;
  return a*(u/(std::hypot(l,u)+l));
}

} // namespace vg_detail

inline VgResult vg_mle(span x,double lambda=NAN,double alpha=NAN,double beta=NAN,
                       double mu=NAN,double tol=1e-10,int maxit=200) {
  namespace g=gh_detail;
  VgResult r;
  const auto fail=[&](VgStatus status,OutcomeReason why) {
    r.status=status;
    r.decision=status==VgStatus::Unbounded ? FitOutcome::nonexistence(why) :
               status==VgStatus::Budget ? FitOutcome::budget() : FitOutcome::failure(why);
    return r;
  };
  const g::Mask free{{std::isnan(lambda),std::isnan(alpha),std::isnan(beta),false,std::isnan(mu)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(lambda) || std::isinf(alpha) || std::isinf(beta) || std::isinf(mu)
      || lambda<=0 || alpha<=0 || alpha<=std::abs(beta)
      || (count && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(VgStatus::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(VgStatus::InvalidInput,OutcomeReason::InvalidInput);
  g::Real center=0,sum=0;
  std::size_t n=0;
  bool hit=free[4], constant=true;
  for (double v:x) {
    if (!std::isfinite(v)) return fail(VgStatus::InvalidInput,OutcomeReason::InvalidInput);
    hit=hit || v==mu;
    constant=constant && v==x[0];
    const g::Real diff=v-center;
    center+=diff/(++n);
    sum+=diff*(v-center);
  }
  // When the location is held off a constant sample, two gamma
  // variables of increasing shape can still concentrate at that offset.
  if ((hit && (free[0] || lambda<=.5 || (constant && free[1]))) ||
      (constant && free[0] && free[1] && free[2]))
    return fail(VgStatus::Unbounded,OutcomeReason::Unbounded);

  bool certified=count==0, unique=true;
  if (lambda==1 && !free[2] && (!free[1] || beta==0)) {
    const auto bounds=free[4] ? vg_detail::locations(x,free[1] ? 1 : alpha,beta)
                              : std::make_pair(mu,mu);
    if (free[4]) mu=interval_midpoint(bounds.first,bounds.second);
    unique=bounds.first==bounds.second;
    if (free[1]) {
      g::Real mad=0;
      for (double v:x) mad+=std::abs(g::Real(v)-mu);
      alpha=n/mad;
    }
    if (!unique) {
      Box box;
      box.axes={fixed(1),fixed(alpha),fixed(beta),interval(bounds.first,bounds.second,true,true)};
      box.axes[1].range.lower_rounded=box.axes[1].range.upper_rounded=free[1];
      r.maximizers.dimension=4;
      r.maximizers.add_box(box);
    }
    certified=true;
  } else if (count==1 && free[2]) {
    beta=vg_detail::tilt(center-mu,lambda,alpha);
    certified=true;
  } else if (count) {
    const g::Real unit=constant ? (free[4] || mu==x[0] ? 1 : std::abs(center-mu)) : std::sqrt(sum/n);
    if (!(unit>0 && std::isfinite(unit))) return r;
    std::vector<g::Real> y;
    y.reserve(n);
    for (double v:x) y.push_back((v-center)/unit);
    const int cap=static_cast<int>(solver_budget(maxit));
    const bool knots=free[4] && lambda<=1;
    auto active=free;
    active[4]=free[4] && !knots;
    std::vector<double> locations;
    if (knots) {
      locations.assign(x.begin(),x.end());
      std::sort(locations.begin(),locations.end());
      locations.erase(std::unique(locations.begin(),locations.end()),locations.end());
      if (locations.size()>std::size_t(enumeration_budget(cap))/n)
        return fail(VgStatus::Budget,OutcomeReason::None);
    } else locations.push_back(mu);

    g::Search search;
    g::Real witness=-INFINITY;
    double knot=NAN;
    for (double location:locations) {
      const auto m=active[4] ? 0 : (location-center)/unit;
      const auto before=search.value;
      for (g::Real l:{2.,.5,5.}) {
        if (!free[0]) l=lambda;
        g::Real b=free[2] ? 0 : beta*unit;
        g::Real a=free[1] ? std::hypot(b,std::sqrt(2*l)) : alpha*unit;
        if (free[2]) b=vg_detail::tilt(-m,l,a);
        const auto start_mu=active[4] ? -2*l*b/((a-b)*(a+b)) : m;
        g::Point p{{l,a,b,0,start_mu}};
        if (l==1 && free[1] && free[2] && !active[4] && !free[0]) {
          // At an end knot a one-sided exponential limit competes
          // with the interior knot solutions.
          g::Real pos=0,neg=0;
          for (auto v:y) {
            pos+=std::max(v-m,g::Real(0));
            neg+=std::max(m-v,g::Real(0));
          }
          if (pos==0 || neg==0) {
            witness=std::max(witness,-1-std::log((pos+neg)/n));
            break;
          }
          const auto u=std::sqrt(pos/n), v=std::sqrt(neg/n);
          p[1]=1/(2*u*v);
          p[2]=p[1]*(u-v)/(v+u);
        }
        if (g::interior(p,true)) {
          if (knots && !free[1]) {
            const auto value=g::loglik(y,p,true);
            if (value>search.value) {search.best=p; search.value=value;}
          } else search.run(y,p,active,std::max(tol,1e-12),cap);
        }
        if (!free[0]) break;
      }
      if (knots && search.value>before) knot=location;
    }
    r.iterations=search.iterations;
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(VgStatus::IterationFailure,OutcomeReason::NoConvergence);
      return fail(VgStatus::Unresolved,OutcomeReason::Unresolved);
    }
    if (witness>=search.value || search.witness>search.value+1e-12*(1+std::abs(search.value)))
      return fail(VgStatus::Unresolved,OutcomeReason::Unresolved);
    if (free[0]) lambda=search.best[0];
    if (free[1]) alpha=search.best[1]/unit;
    if (free[2]) beta=search.best[2]/unit;
    if (free[4]) mu=knots ? knot : double(center+unit*search.best[4]);
  }
  if (!vg_detail::valid(lambda,alpha,beta,mu)) return r;
  r.lambda=lambda; r.alpha=alpha; r.beta=beta; r.mu=mu;
  g::Real value=0;
  for (double v:x) value+=distributions::dvg(v,lambda,alpha,beta,mu,true);
  r.logLik=value;
  if (!std::isfinite(r.logLik)) return r;
  if (r.iterations) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{lambda,alpha,beta,mu},{free[0] ? lambda : 0,
        free[1] ? alpha : 0,free[2] ? alpha : 0,free[4] ? 1/alpha : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None)
      return fail(VgStatus::NumericalFailure,OutcomeReason::Tolerance);
  }
  r.status=VgStatus::Ok;
  r.decision=certified ? FitOutcome::estimate(true,unique) : FitOutcome::undetermined();
  return r;
}

} // namespace cppunivariate
