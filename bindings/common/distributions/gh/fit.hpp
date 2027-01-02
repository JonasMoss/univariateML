#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/gh/mle.hpp"

namespace umvl_binding {

inline FitResult fit_gh(cppunivariate::span x,Held lambda_arg={},Held alpha_arg={},Held beta_arg={},
                         Held delta_arg={},Held mu_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject=[](const std::string& s) {return invalid_argument(failure(s,{}));};
  for (const Held& h:{lambda_arg,alpha_arg,beta_arg,delta_arg,mu_arg})
    if (h.supplied && (h.length!=1 || !std::isfinite(h.value)))
      return reject("Held GH coefficients must be finite scalars.");
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::gh_mle(x,value(lambda_arg),value(alpha_arg),value(beta_arg),
                                    value(delta_arg),value(mu_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"lambda",lambda_arg.supplied},
      {"alpha",alpha_arg.supplied},{"beta",beta_arg.supplied},
      {"delta",delta_arg.supplied},{"mu",mu_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"lambda","alpha","beta","delta","mu"}));
  };
  switch (r.status) {
    case cppunivariate::GhStatus::Unbounded:
      return stop("The generalized hyperbolic likelihood is unbounded. A concentrating density can diverge at an observation.");
    case cppunivariate::GhStatus::Limit:
      if (!o.certified && !(lambda_arg.supplied && (lambda_arg.value==1 || lambda_arg.value==-.5)))
        return stop("No finite generalized hyperbolic fit found reaches the likelihood of a limiting law ("+stop_model(r.stop_detail.limit_model)+").");
      if (r.stop_detail.limit_model==cppunivariate::StopModel::GhSkewT)
        return stop("The likelihood has its supremum at the generalized hyperbolic skew t limit.");
      if (r.stop_detail.limit_model==cppunivariate::StopModel::VarianceGamma)
        return stop("The likelihood has its supremum at a variance-gamma limit with zero scale.");
      return stop("The held-index GH fit selects a subfamily limit ("+stop_model(r.stop_detail.limit_model)+").");
    case cppunivariate::GhStatus::InvalidArgument:
      return done(reject("GH requires alpha > abs(beta), delta > 0 and positive controls."));
    case cppunivariate::GhStatus::InvalidInput:
      return done(failure("GH requires nonempty finite data.",{}));
    case cppunivariate::GhStatus::Budget: return stop("GH exhausted its work budget. Increase iterlim.");
    case cppunivariate::GhStatus::IterationFailure: return stop("GH did not converge. Increase iterlim.");
    case cppunivariate::GhStatus::Unresolved: return stop("The conditional GH likelihood is unresolved.");
    case cppunivariate::GhStatus::NumericalFailure: return stop("GH could not establish numerical accuracy.");
    case cppunivariate::GhStatus::TiltResolution:
      return stop("The GH tilt maximum is interior but too close to the boundary to resolve in double precision.");
    case cppunivariate::GhStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"lambda",r.lambda},{"alpha",r.alpha},{"beta",r.beta},{"delta",r.delta},{"mu",r.mu}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
