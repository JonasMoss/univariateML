#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/sinexp/mle.hpp"
namespace umvl_binding {
inline FitResult fit_sinexp(cppunivariate::span x,Held freq={}) {
  if (freq.supplied && (freq.length!=1 || !std::isfinite(freq.value) || freq.value<0))
    return invalid_argument(failure("freq must be a finite nonnegative scalar.",{}));
  const auto r=cppunivariate::sinexp_mle(x,freq.supplied ? freq.value : NAN);
  const auto o=cppunivariate::outcome(r);
  FitResult out;
  if (r.status==cppunivariate::SinexpStatus::Unattained) {
    out=stop_failure(failure("The finite sine likelihood supremum is not attained for distinct observations.",{}),
                     r.stop_detail,outcome_payload(o),{"freq"});
  } else if (r.status==cppunivariate::SinexpStatus::InvalidInput) {
    out=failure("sinexp requires nonempty finite nonnegative data with positive density.",{});
  } else if (r.status!=cppunivariate::SinexpStatus::Ok) {
    out=failure("The sine log likelihood is outside the numerical range.",{});
  } else {
    out.estimates={{"freq",r.freq}};
    out.logLik=r.logLik;
    out.has_fixed=true;
    if (freq.supplied) out.fixed.push_back("freq");
    attach_maximizer_set(out,r.maximizers,"sinexp",[&](const auto& p) {
      return x.size()*cppunivariate::distributions::dsinexp(x[0],p[0],true);
    });
  }
  return with_outcome(std::move(out),o,static_cast<int>(r.status),{{"freq",freq.supplied}});
}
} // namespace umvl_binding
