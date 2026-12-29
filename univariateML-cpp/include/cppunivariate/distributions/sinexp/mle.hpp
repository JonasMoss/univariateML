#pragma once
#include "dpqr.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/stop_detail.hpp"

namespace cppunivariate {
enum class SinexpStatus { Ok, Unattained, InvalidArgument, InvalidInput, NumericalFailure };
struct SinexpResult {
  double freq=NAN, logLik=NAN;
  SinexpStatus status=SinexpStatus::NumericalFailure;
  MaximizerSet maximizers;
  StopDetail stop_detail;
};
inline FitOutcome outcome(const SinexpResult& r) {
  switch (r.status) {
    case SinexpStatus::Ok: return FitOutcome::estimate(true,!r.maximizers.size);
    case SinexpStatus::Unattained: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case SinexpStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case SinexpStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    default: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
}
inline SinexpResult sinexp_mle(span x,double freq=NAN) {
  SinexpResult r;
  if (!std::isnan(freq) && !sinexp_detail::valid(freq)) {
    r.status=SinexpStatus::InvalidArgument;
    return r;
  }
  if (x.empty()) {r.status=SinexpStatus::InvalidInput;return r;}
  bool constant=true;
  namespace tw=special::two_word;
  tw::Number upper{0,0};
  for (double v:x) {
    if (!(v>=0 && std::isfinite(v))) {r.status=SinexpStatus::InvalidInput;return r;}
    constant=constant && v==x[0];
    upper=tw::add(upper,tw::add(tw::log_two(),{-v,0}));
  }
  if (std::isnan(freq)) {
    // Lindemann-Weierstrass and Kronecker apply to the *exact* input
    // values, even when exp(-x) rounds to zero or the observations tie
    // after transformation. Never test distinctness in phase space.
    if (!constant) {
      r.stop_detail.loglik_upper=upper.high;
      r.status=SinexpStatus::Unattained;
      return r;
    }
    const double u=sinexp_detail::centered(x[0]);
    const double spacing=1/std::abs(u);
    freq=(u>0 ? .25 : .75)*spacing;
    r.maximizers.dimension=1;
    if (r.maximizers.add_progression({freq,spacing})!=MaxsetStatus::Ok) return r;
  }
  tw::Number sum{0,0};
  for (double v:x) {
    const double ld=distributions::dsinexp(v,freq,true);
    if (ld==-INFINITY && v==0) {r.status=SinexpStatus::InvalidInput;return r;}
    sum=tw::add(sum,{ld,0});
  }
  if (!std::isfinite(sum.high)) return r;
  r.freq=freq;
  r.logLik=sum.high;
  r.status=SinexpStatus::Ok;
  return r;
}
} // namespace cppunivariate
