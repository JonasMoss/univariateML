#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/sas/mle.hpp"

namespace umvl_binding {

inline FitResult fit_sas(cppunivariate::span x,Held mu_arg={},Held sigma_arg={},Held epsilon_arg={},
                         Held delta_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject=[](const std::string& s) {return invalid_argument(failure(s,{}));};
  for (const Held& h:{mu_arg,sigma_arg,epsilon_arg,delta_arg})
    if (h.supplied && (h.length!=1 || !std::isfinite(h.value)))
      return reject("Held SAS coefficients must be finite scalars.");
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::sas_mle(x,value(mu_arg),value(sigma_arg),value(epsilon_arg),
                                    value(delta_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"mu",mu_arg.supplied},
      {"sigma",sigma_arg.supplied},{"epsilon",epsilon_arg.supplied},
      {"delta",delta_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"mu","sigma","epsilon","delta"}));
  };
  switch (r.status) {
    case cppunivariate::SasStatus::Unbounded:
      return stop("The sinh-arcsinh likelihood is unbounded.");
    case cppunivariate::SasStatus::AsinhLimit:
      return stop("The supremum is not attained. The limiting law is a location-scale transform of asinh(Z) for standard normal Z.");
    case cppunivariate::SasStatus::LogAsinhLimit:
      return stop("The supremum is not attained. Log distances from the held location follow a location-scale transform of asinh(Z) in the limit.");
    case cppunivariate::SasStatus::InvalidArgument:
      return done(reject("SAS requires sigma > 0, delta > 0 and positive controls."));
    case cppunivariate::SasStatus::InvalidInput:
      return done(failure("SAS requires nonempty finite data.",{}));
    case cppunivariate::SasStatus::IterationFailure: return stop("SAS did not converge. Increase iterlim.");
    case cppunivariate::SasStatus::Unresolved: return stop("The conditional SAS likelihood is unresolved.");
    case cppunivariate::SasStatus::NumericalFailure: return stop("SAS could not establish numerical accuracy.");
    case cppunivariate::SasStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"mu",r.mu},{"sigma",r.sigma},{"epsilon",r.epsilon},{"delta",r.delta}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
