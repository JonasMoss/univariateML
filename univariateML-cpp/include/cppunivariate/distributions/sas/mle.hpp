#pragma once
#include "likelihood.hpp"
#include "limits.hpp"
#include "../norm/mle.hpp"
#include "../../core/likelihood_polish.hpp"

namespace cppunivariate {

enum class SasStatus {
  Ok, Unbounded, LogAsinhLimit, InvalidInput, InvalidArgument, Unresolved,
  IterationFailure, NumericalFailure, AsinhLimit
};

struct SasResult {
  double mu=NAN, sigma=NAN, epsilon=NAN, delta=NAN, logLik=NAN;
  int iterations=0;
  SasStatus status=SasStatus::NumericalFailure;
  StopDetail stop_detail;
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};

inline FitOutcome outcome(const SasResult& result) { return result.decision; }

inline SasResult sas_mle(span x,double mu=NAN,double sigma=NAN,double epsilon=NAN,
                         double delta=NAN,double tol=1e-10,int maxit=200) {
  namespace s=sas_detail;
  SasResult r;
  const auto fail=[&](SasStatus status,OutcomeReason why) {
    r.status=status;
    r.decision=status==SasStatus::Unbounded ?
        FitOutcome::nonexistence(why) : FitOutcome::failure(why);
    return r;
  };
  const s::Mask free{{std::isnan(mu),std::isnan(sigma),std::isnan(epsilon),std::isnan(delta)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(mu) || std::isinf(sigma) || std::isinf(epsilon) || std::isinf(delta)
      || sigma<=0 || delta<=0 || (count && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(SasStatus::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(SasStatus::InvalidInput,OutcomeReason::InvalidInput);
  bool hit=free[0], constant=true;
  for (double v:x) {
    if (!std::isfinite(v)) return fail(SasStatus::InvalidInput,OutcomeReason::InvalidInput);
    hit=hit || v==mu;
    constant=constant && v==x[0];
  }
  // At a data point let sigma=exp(-t) and delta=1/t. Even with
  // epsilon held, the log likelihood grows as m*t - n*log(t) + O(1).
  if ((hit && free[1] && free[3]) ||
      (constant && ((hit && free[1]) || (free[3] && (hit || free[2])))))
    return fail(SasStatus::Unbounded,OutcomeReason::Unbounded);
  if (!hit && free[1] && (free[2] || free[3])) {
    s::Boundary face;
    if (face.check(x,mu,epsilon,delta,maxit)) {
      r.iterations=face.iterations;
      if (face.exhausted) return fail(SasStatus::IterationFailure,OutcomeReason::NoConvergence);
      if (face.detail.candidates.empty()) return r;
      r.stop_detail=std::move(face.detail);
      r.status=r.stop_detail.limit_model==StopModel::AsinhNormal ?
          SasStatus::AsinhLimit : SasStatus::LogAsinhLimit;
      r.decision=FitOutcome::limit();
      return r;
    }
  }

  bool certified=count==0;
  if (epsilon==0 && delta==1) {
    const auto fit=norm_mle(x,mu,sigma);
    if (fit.status!=NormStatus::Ok) return r;
    r.mu=fit.mean; r.sigma=fit.sd; r.epsilon=0; r.delta=1;
    r.logLik=fit.logLik;
    r.status=SasStatus::Ok;
    r.decision=outcome(fit);
    return r;
  }
  if (constant && free[2]) {
    // With the scale and delta fixed the kernel peaks at u=0.
    if (free[0]) mu=x[0];
    const s::Transform t(x[0],mu,sigma,0,delta);
    epsilon=t.u;
    certified=true;
  } else if (count) {
    const auto moments=norm_detail::moments(x);
    const double center=moments.mean;
    const double unit=constant ? (free[1] ? std::abs(x[0]-mu) : sigma) : moments.sd;
    if (!(unit>0 && std::isfinite(unit) && std::isfinite(center))) return r;
    std::vector<s::Real> y;
    y.reserve(x.size());
    for (double v:x) y.push_back((s::Real(v)-center)/unit);
    std::sort(y.begin(),y.end());
    const auto quantile=[&](int k) {
      const std::size_t i=(y.size()-1)*k;
      return y[i/4]+(i%4)*(y[(i+3)/4]-y[i/4])/4;
    };
    const s::Real mid=quantile(2),lo=quantile(1),hi=quantile(3);
    const s::Real width=hi-lo, z=std::asinh(s::Real(.6744897501960817));
    const bool shapes=!free[0] && !free[1];
    const int cap=static_cast<int>(solver_budget(maxit));
    s::Search search;
    // Match the normal-transformed quartile span. With free location,
    // compare a median match to one using the two half-spans as well.
    for (int mode=0;mode<3;++mode) {
      s::Real m=free[0] ? mid : (s::Real(mu)-center)/unit;
      s::Real b=free[1] ? 1 : s::Real(sigma)/unit;
      s::Real d=free[3] ? 1 : delta;
      s::Real e=free[2] ? 0 : epsilon;
      if (mode==2) {
        if (free[0]) m=0;
      } else {
        if (free[3] && width>0) {
          const auto span_a=std::asinh((hi-m)/b)-std::asinh((lo-m)/b);
          if (span_a>0) d=2*z/span_a;
        }
        if (mode==1 && free[2] && width>0) {
          const auto skew=(hi+lo-2*mid)/(width*std::tanh(z/(2*d)));
          if (!(std::abs(skew)<1)) continue;
          e=d*std::atanh(skew);
        }
        if (free[1] && width>0) b=width/(2*std::cosh(e/d)*std::sinh(z/d));
        if (free[0]) m=mid-b*std::sinh(e/d);
        else if (free[2]) e=d*std::asinh((mid-m)/b);
      }
      if (!(b>0 && std::isfinite(b) && std::isfinite(m) && std::isfinite(e) && d>0 && std::isfinite(d))) continue;
      search.run(y,{{m,std::log(b),e,d}},free,std::max(tol,1e-12),cap);
      if (shapes && std::isfinite(search.value)) break;
    }
    if (!constant && free[0] && free[1] && free[2] && !free[3]) {
      // Compare with the limits at a location outside the data. Before one
      // wins, search from finite points beside it and probe nearer ones.
      const auto reached=[&] { return std::max(search.value,search.witness); };
      // Without a finite fit, a search that drifted into the limit may equal it
      // to rounding.
      const auto above=[&](double ll) {
        const s::Real slack=1e-12*(1+std::abs(reached()));
        return ll/x.size()>reached()+(std::isfinite(search.value) ? slack : -slack);
      };
      const bool exhausted=search.exhausted;
      std::array<s::LocationLimit,2> sides{{s::location_limit(y,delta,1),s::location_limit(y,delta,-1)}};
      for (const auto& side:sides) if (above(side.ll)) {
        for (s::Real ratio:{.3L,.03L})
          search.run(y,side.finite(ratio,delta),free,std::max(tol,1e-12),std::min(cap,40));
        for (s::Real ratio:{1e-2L,1e-3L}) {
          const s::Real value=s::evaluate(y,side.finite(ratio,delta),false).value;
          if (std::isfinite(value)) search.witness=std::max(search.witness,value);
        }
      }
      search.exhausted=exhausted;
      const auto& best=sides[sides[1].ll>sides[0].ll];
      if (above(best.ll)) {
        r.iterations=search.iterations;
        const s::Real edge=best.sign>0 ? y.front() : y.back();
        const double threshold=center+unit*best.threshold;
        const double datum=center+unit*edge;
        if (!(std::abs(std::abs(s::Real(datum)-threshold)-unit*best.gap)<=1e-6*unit*best.gap))
          return fail(SasStatus::NumericalFailure,OutcomeReason::Conditioning);
        r.stop_detail=limit_detail({threshold,double(best.offset+std::log(s::Real(unit))),1/delta},
            double(best.ll-x.size()*std::log(s::Real(unit))),
            best.sign>0 ? StopModel::TranslatedExpAsinh : StopModel::ReflectedExpAsinh);
        if (r.stop_detail.candidates.empty()) return r;
        r.status=SasStatus::LogAsinhLimit;
        r.decision=FitOutcome::limit(false);
        return r;
      }
    }
    r.iterations=search.iterations;
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(SasStatus::IterationFailure,OutcomeReason::NoConvergence);
      return fail(SasStatus::Unresolved,OutcomeReason::Unresolved);
    }
    if (search.witness>search.value+1e-12*(1+std::abs(search.value)))
      return fail(SasStatus::Unresolved,OutcomeReason::Unresolved);
    if (free[0]) mu=center+unit*search.best[0];
    if (free[1]) sigma=unit*std::exp(search.best[1]);
    if (free[2]) epsilon=search.best[2];
    if (free[3]) delta=search.best[3];
    // For held symmetric shapes the scale-only fit is strictly
    // concave in log scale. At delta >= 1 the joint fit is strictly
    // concave in inverse scale and standardized negative location.
    const bool symmetric=!free[2] && !free[3] && epsilon==0;
    certified=shapes || constant || (symmetric && (!free[0] || delta>=1));
  }
  if (!s::valid(mu,sigma,epsilon,delta)) return r;
  r.mu=mu; r.sigma=sigma; r.epsilon=epsilon; r.delta=delta;
  s::Real total=0;
  for (double v:x) total+=distributions::dsas(v,mu,sigma,epsilon,delta,true);
  r.logLik=total;
  if (!std::isfinite(r.logLik)) return r;
  if (r.iterations) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{mu,sigma,epsilon,delta},{free[0] ? sigma : 0,free[1] ? sigma : 0,
        free[2] ? std::max(1.,std::abs(epsilon)) : 0,free[3] ? delta : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None)
      return fail(SasStatus::NumericalFailure,OutcomeReason::Tolerance);
  }
  r.status=SasStatus::Ok;
  r.decision=certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
  return r;
}

} // namespace cppunivariate
