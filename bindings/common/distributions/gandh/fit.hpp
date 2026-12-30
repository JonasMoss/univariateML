#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/gandh/mle.hpp"

namespace umvl_binding {

inline FitResult fit_gandh(cppunivariate::span x,Held mu_arg={},Held sigma_arg={},
    Held g_arg={},Held h_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject=[](const std::string& s) {return invalid_argument(failure(s,{}));};
  for (const Held& item:{mu_arg,sigma_arg,g_arg,h_arg})
    if (item.supplied && (item.length!=1 || !std::isfinite(item.value)))
      return reject("Held Tukey g-and-h coefficients must be finite scalars.");
  const auto value=[](Held item) {return item.supplied ? item.value : NAN;};
  const auto r=cppunivariate::gandh_mle(x,value(mu_arg),value(sigma_arg),
                                    value(g_arg),value(h_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"mu",mu_arg.supplied},
      {"sigma",sigma_arg.supplied},{"g",g_arg.supplied},{"h",h_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"mu","sigma","g","h"}));
  };
  switch (r.status) {
    case cppunivariate::GandhStatus::Unbounded:
      return stop("The Tukey g-and-h likelihood is unbounded. Hold g and h to fit nonconstant data.");
    case cppunivariate::GandhStatus::Unattained:
      return stop("The Tukey g-and-h likelihood supremum is not attained.");
    case cppunivariate::GandhStatus::InvalidArgument:
      return done(reject("Tukey g-and-h requires sigma > 0, h >= 0 and positive controls."));
    case cppunivariate::GandhStatus::InvalidInput:
      return done(failure("Tukey g-and-h requires nonempty finite observations inside the support.",{}));
    case cppunivariate::GandhStatus::IterationFailure:
      return stop("The Tukey g-and-h fit did not converge. Increase iterlim.");
    case cppunivariate::GandhStatus::Unresolved:
      return stop("The conditional Tukey g-and-h likelihood is unresolved.");
    case cppunivariate::GandhStatus::NumericalFailure:
      return stop("The Tukey g-and-h fit could not establish numerical accuracy.");
    case cppunivariate::GandhStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"mu",r.mu},{"sigma",r.sigma},{"g",r.g},{"h",r.h}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}

} // namespace umvl_binding
