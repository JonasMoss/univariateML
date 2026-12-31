#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/hyperbolic/mle.hpp"

namespace umvl_binding {

inline FitResult fit_hyperbolic(cppunivariate::span x,Held alpha_arg={},Held beta_arg={},
    Held delta_arg={},Held mu_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject = [](const std::string& text) { return invalid_argument(failure(text,{})); };
  for (const Held& h : {alpha_arg,beta_arg,delta_arg,mu_arg})
    if (h.supplied && (h.length != 1 || !std::isfinite(h.value)))
      return reject("Each held hyperbolic parameter must be a finite scalar.");
  const auto value = [](Held h) { return h.supplied ? h.value : NAN; };
  const auto r = cppunivariate::hyperbolic_mle(x,value(alpha_arg),value(beta_arg),
                                              value(delta_arg),value(mu_arg),tol,iterlim);
  const auto o = cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"alpha",alpha_arg.supplied},
      {"beta",beta_arg.supplied},{"delta",delta_arg.supplied},{"mu",mu_arg.supplied}};
  const auto done = [&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop = [&](const std::string& msg) {
    return done(stop_failure(failure(msg,{}),r.stop_detail,outcome_payload(o),
                             {"alpha","beta","delta","mu"}));
  };
  const std::string lead = o.certified ? "The hyperbolic likelihood has its supremum at " :
                                        "The numerical likelihood comparison selects ";
  switch (r.status) {
    case cppunivariate::HyperbolicStatus::InvalidArgument:
      return done(reject("Hyperbolic fitting requires alpha > abs(beta), delta > 0 and positive controls."));
    case cppunivariate::HyperbolicStatus::InvalidInput:
      return done(failure("Hyperbolic fitting requires nonempty finite data.",{}));
    case cppunivariate::HyperbolicStatus::Unbounded:
      return stop("The hyperbolic likelihood is unbounded on this constant sample.");
    case cppunivariate::HyperbolicStatus::NormalLimit:
      return stop(lead+"a normal limit.");
    case cppunivariate::HyperbolicStatus::LaplaceLimit:
      return stop(lead+(r.stop_detail.limit_model == cppunivariate::StopModel::Laplace ?
                        "a Laplace limit." : "an asymmetric Laplace limit."));
    case cppunivariate::HyperbolicStatus::ExponentialLimit:
      return stop(lead+"a shifted or reflected exponential limit.");
    case cppunivariate::HyperbolicStatus::GigLimit:
      return stop(lead+"a one-sided generalized inverse Gaussian limit of index one.");
    case cppunivariate::HyperbolicStatus::Budget:
      return stop("The hyperbolic search exhausted its work budget. Increase iterlim.");
    case cppunivariate::HyperbolicStatus::Unresolved:
      return stop("The hyperbolic likelihood comparison is unresolved.");
    case cppunivariate::HyperbolicStatus::IterationFailure:
      return stop("The hyperbolic solver did not converge. Increase iterlim.");
    case cppunivariate::HyperbolicStatus::Unsupported:
      return stop("Unsupported hyperbolic parameter holds.");
    case cppunivariate::HyperbolicStatus::NumericalFailure:
      return stop("The hyperbolic fit could not establish numerical accuracy.");
    case cppunivariate::HyperbolicStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"alpha",r.alpha},{"beta",r.beta},{"delta",r.delta},{"mu",r.mu}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
}  // namespace umvl_binding
