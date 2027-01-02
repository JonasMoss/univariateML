#pragma once
#include "../../core/libm.hpp"
#include "search.hpp"

namespace cppunivariate { namespace g_transform {

enum class Status { Ok, Unbounded, Unattained, InvalidInput, InvalidArgument,
                    IterationFailure, Unresolved, NumericalFailure };

struct Fit {
  double mu=NAN,sigma=NAN,g=NAN,tail=NAN,logLik=NAN;
  int iterations=0;
  Status status=Status::NumericalFailure;
  StopDetail stop_detail;
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};

// X sorted. The two fixed-shape scale-collapse terms have orders t
// and -t/h. An equality leaves a skew correction of order sqrt(t)
// and, for symmetric shapes, a correction of order log(t).
inline bool h_spike(const std::vector<double>& x,double mu,double sigma,double g,double h) {
  const bool location=std::isnan(mu),scale=std::isnan(sigma),skew=std::isnan(g);
  if (skew && (location || scale) && (h==0 || std::isnan(h))) return true;
  const auto n=x.size();
  if (skew && location && scale) return true;
  if (skew && (location || scale)) {
    for (double endpoint:{x.front(),x.back()}) {
      const auto m=static_cast<std::size_t>(std::count(x.begin(),x.end(),endpoint));
      if (location && 2*m>n-m) return true;
      if (scale && mu!=endpoint && m>n-m) return true;
    }
  }
  if (!scale || !(h>0)) return false;
  for (std::size_t i=0;i<n;) {
    std::size_t j=i+1;
    while (j<n && x[j]==x[i]) ++j;
    if (location || x[i]==mu) {
      const std::size_t m=j-i;
      // Growing skew lets observations on its long side cost only
      // O(log(t)) with sigma=exp(-t) and |g|=t.
      if (skew && libm::fma(Real(h),Real(m),-Real(std::min(i,n-j)))>0) return true;
      const Real slope=libm::fma(Real(h),Real(m),-Real(n-m));
      if (slope>0 || (slope==0 &&
          ((g>0 && j<n) || (g<0 && i>0) || (g==0 && h<1)))) return true;
    }
    i=j;
  }
  return false;
}

template<bool H>
inline Fit conditional(span x,double mu,double sigma,double g,double tail,double tol,int maxit) {
  Fit r;
  const auto fail=[&](Status status,OutcomeReason why) {
    r.status=status;
    r.decision=(status==Status::Unbounded || status==Status::Unattained)
        ? FitOutcome::nonexistence(why) : FitOutcome::failure(why);
    return r;
  };
  const Mask free{{std::isnan(mu),std::isnan(sigma),std::isnan(g),std::isnan(tail)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(mu) || std::isinf(sigma) || sigma<=0 || std::isinf(g) ||
      std::isinf(tail) || tail<0 || (count && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(Status::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(Status::InvalidInput,OutcomeReason::InvalidInput);
  bool hit=free[0],constant=true;
  for (double v:x) {
    if (!std::isfinite(v)) return fail(Status::InvalidInput,OutcomeReason::InvalidInput);
    hit=hit || v==mu;
    constant=constant && v==x[0];
  }
  if (hit && free[1] && (free[3] || constant))
    return fail(Status::Unbounded,OutcomeReason::Unbounded);
  if (g==0 && tail==0) {
    const auto fit=norm_mle(x,mu,sigma);
    if (fit.status!=NormStatus::Ok) return r;
    r.mu=fit.mean; r.sigma=fit.sd; r.g=0; r.tail=0; r.logLik=fit.logLik;
    r.status=Status::Ok; r.decision=outcome(fit);
    return r;
  }
  if (!H && constant && free[0] && free[2])
    return fail(Status::Unattained,OutcomeReason::Unattained);

  if (count) {
    std::vector<double> sorted(x.begin(),x.end());
    std::sort(sorted.begin(),sorted.end());
    if constexpr (H) {
      if (h_spike(sorted,mu,sigma,g,tail))
        return fail(Status::Unbounded,OutcomeReason::Unbounded);
    }
    if (constant && !free[0] && hit)
      return fail(Status::Unresolved,OutcomeReason::Unresolved);
    const auto moments=norm_detail::moments(x);
    const double center=moments.mean;
    const double unit=constant ? (free[1] ? std::abs(x[0]-mu) : sigma) : moments.sd;
    if (!(unit>0 && std::isfinite(unit) && std::isfinite(center))) return r;
    std::vector<Real> y;
    y.reserve(x.size());
    for (double v:sorted) y.push_back((Real(v)-center)/unit);
    Search<H> search;
    const Point p{{(Real(mu)-center)/unit,std::log(Real(sigma)/unit),g,tail}};
    search.fit(y,p,free,std::clamp(tol,1e-12,1e-10),static_cast<int>(solver_budget(maxit)));
    r.iterations=search.iterations;
    if (!H && !constant && free[2]) {
      const Real step=std::clamp(tol,1e-12,1e-10);
      const int cap=static_cast<int>(solver_budget(maxit));
      // A free tail starts at three values and at the fitted one.
      std::vector<Real> tails{p[3]};
      if (free[3]) {
        tails={0,.2,1};
        if (std::isfinite(search.value)) tails.push_back(search.best[3]);
      }
      Shoulder far;
      for (Real t:tails) {
        Point q=p;
        q[3]=t;
        const auto peak=shoulder(y,q,free,100);
        if (peak.value>search.value-.3) search.run(y,peak.at,free,step,cap);
        if (!free[0]) continue;
        const auto end=shoulder(y,q,free,1e6);
        if (end.value>far.value) far=end;
      }
      r.iterations=search.iterations;
      // A better value at the far end of the skew refutes the fit.
      if (std::isfinite(far.value)) {
        Search<H> limit;
        if (free[3]) limit.run(y,far.at,Mask{{free[0],free[1],false,true}},step,cap);
        search.witness=std::max({search.witness,far.value,limit.witness});
      }
    }
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(Status::IterationFailure,OutcomeReason::NoConvergence);
      return fail(Status::Unresolved,OutcomeReason::Unresolved);
    }
    if (search.witness>search.value+1e-12*(1+std::abs(search.value)))
      return fail(Status::Unresolved,OutcomeReason::Unresolved);
    if (free[0]) mu=center+unit*search.best[0];
    if (free[1]) sigma=unit*std::exp(search.best[1]);
    if (free[2]) g=search.best[2];
    if (free[3]) tail=search.best[3];
    if ((free[0] && !accuracy_detail::location_projection(mu,center,unit,search.best[0],sigma,tol)) ||
        (free[1] && !accuracy_detail::scale_projection(sigma,unit,search.best[1],tol))) return r;
  }
  if (!valid(mu,sigma,g,tail)) return r;
  r.mu=mu; r.sigma=sigma; r.g=g; r.tail=tail;
  accuracy_detail::ScalarSum total;
  for (double v:x) {
    if (H && !count && tail==0 && edge_residual(v,mu,sigma,g)<=0)
      return fail(Status::InvalidInput,OutcomeReason::InvalidInput);
    total.add(density<H>(v,mu,sigma,g,tail,true));
  }
  r.logLik=total.value;
  if (!std::isfinite(r.logLik)) return r;
  if (count) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{mu,sigma,g,tail},{free[0] ? sigma : 0,free[1] ? sigma : 0,
        free[2] ? std::max(1.,std::abs(g)) : 0,free[3] ? std::max(1.,tail) : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None) {
      // When the data span a few spacings of their value, no tolerance helps.
      const bool spacing=r.stop_detail.attainable_tol>1e-3;
      if (spacing) r.stop_detail.accuracy_stop=AccuracyStop::Conditioning;
      return fail(Status::NumericalFailure,
                  spacing ? OutcomeReason::Conditioning : OutcomeReason::Tolerance);
    }
  }
  r.status=Status::Ok;
  r.decision=count ? FitOutcome::undetermined() : FitOutcome::singleton(true);
  return r;
}

} } // namespace cppunivariate::g_transform
