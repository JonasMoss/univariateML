#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/gk/mle.hpp"

namespace umvl_binding {

inline FitResult fit_gk(cppunivariate::span x,Held mu_arg={},Held sigma_arg={},
    Held g_arg={},Held k_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject=[](const std::string& s) {return invalid_argument(failure(s,{}));};
  for (const Held& item:{mu_arg,sigma_arg,g_arg,k_arg})
    if (item.supplied && (item.length!=1 || !std::isfinite(item.value)))
      return reject("Held g-and-k coefficients must be finite scalars.");
  const auto value=[](Held item) {return item.supplied ? item.value : NAN;};
  const auto r=cppunivariate::gk_mle(x,value(mu_arg),value(sigma_arg),
                                    value(g_arg),value(k_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"mu",mu_arg.supplied},
      {"sigma",sigma_arg.supplied},{"g",g_arg.supplied},{"k",k_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"mu","sigma","g","k"}));
  };
  switch (r.status) {
    case cppunivariate::GkStatus::Unbounded:
      return stop("The g-and-k likelihood is unbounded. Hold k to fit nonconstant data.");
    case cppunivariate::GkStatus::Unattained:
      return stop("The g-and-k likelihood supremum is not attained.");
    case cppunivariate::GkStatus::InvalidArgument:
      return done(reject("g-and-k requires sigma > 0, k >= 0 and positive controls."));
    case cppunivariate::GkStatus::InvalidInput:
      return done(failure("g-and-k requires nonempty finite observations inside the support.",{}));
    case cppunivariate::GkStatus::IterationFailure:
      return stop("The g-and-k fit did not converge. Increase iterlim.");
    case cppunivariate::GkStatus::Unresolved:
      return stop("The conditional g-and-k likelihood is unresolved.");
    case cppunivariate::GkStatus::NumericalFailure:
      return stop("The g-and-k fit could not establish numerical accuracy.");
    case cppunivariate::GkStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"mu",r.mu},{"sigma",r.sigma},{"g",r.g},{"k",r.k}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}

} // namespace umvl_binding
