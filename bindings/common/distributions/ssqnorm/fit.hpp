#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/ssqnorm/mle.hpp"

namespace umvl_binding {
inline FitResult fit_ssqnorm(cppunivariate::span x, Held mu = {}, Held sigma = {}) {
  if (mu.supplied && (mu.length != 1 || !std::isfinite(mu.value)))
    return invalid_argument(failure("mu must be a finite scalar.",{}));
  if (sigma.supplied && (sigma.length != 1 || !(sigma.value > 0 && std::isfinite(sigma.value))))
    return invalid_argument(failure("sigma must be a positive finite scalar.",{}));
  const auto r = cppunivariate::ssqnorm_mle(x, mu.supplied ? mu.value : NAN,
                                          sigma.supplied ? sigma.value : NAN);
  const auto o = cppunivariate::outcome(r);
  FitResult out;
  switch (r.status) {
    case cppunivariate::SsqnormStatus::InvalidInput:
      out = failure("The signed squared normal requires nonempty finite data.",{});
      break;
    case cppunivariate::SsqnormStatus::InvalidArgument:
      out = invalid_argument(failure("Supply a finite mu and a positive finite sigma.",{}));
      break;
    case cppunivariate::SsqnormStatus::Unbounded:
      out = stop_failure(failure(mu.supplied ?
        "The signed squared normal likelihood is unbounded because mu equals an observation." :
        "The signed squared normal likelihood is unbounded as mu approaches an observation. Hold mu away from the data.",
        {}), {}, outcome_payload(o), {});
      break;
    case cppunivariate::SsqnormStatus::NumericalFailure:
      out = failure("The scale or log likelihood is outside the attainable numerical range.",{});
      break;
    case cppunivariate::SsqnormStatus::Ok:
      out.estimates = {{"mu",r.mu},{"sigma",r.sigma}};
      out.logLik = r.logLik;
      out.has_fixed = true;
      out.fixed.push_back("mu");
      if (sigma.supplied) out.fixed.push_back("sigma");
      break;
  }
  return with_outcome(std::move(out),o,static_cast<int>(r.status),
                      {{"mu",mu.supplied},{"sigma",sigma.supplied}});
}
}  // namespace umvl_binding
