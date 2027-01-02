#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/vg/mle.hpp"

namespace umvl_binding {

inline FitResult fit_vg(cppunivariate::span x,Held lambda_arg={},Held alpha_arg={},Held beta_arg={},
                         Held mu_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject=[](const std::string& s) {return invalid_argument(failure(s,{}));};
  for (const Held& h:{lambda_arg,alpha_arg,beta_arg,mu_arg})
    if (h.supplied && (h.length!=1 || !std::isfinite(h.value)))
      return reject("Held VG coefficients must be finite scalars.");
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::vg_mle(x,value(lambda_arg),value(alpha_arg),value(beta_arg),
                                    value(mu_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"lambda",lambda_arg.supplied},
      {"alpha",alpha_arg.supplied},{"beta",beta_arg.supplied},
      {"mu",mu_arg.supplied}};
  const auto done=[&](FitResult result) {
    if (o.kind==cppunivariate::OutcomeKind::Estimate)
      attach_maximizer_set(result,r.maximizers,"vg",[&](const auto&){return r.logLik;});
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"lambda","alpha","beta","mu"}));
  };
  switch (r.status) {
    case cppunivariate::VgStatus::Unbounded:
      return stop("The variance-gamma likelihood is unbounded. A concentrating density can diverge at an observation.");
    case cppunivariate::VgStatus::GammaLimit:
      return stop(o.certified ? "The variance-gamma likelihood has its supremum at a one-sided gamma limit." :
                  "No finite variance-gamma fit found reaches the likelihood of a one-sided gamma limit.");
    case cppunivariate::VgStatus::NormalLimit:
      return stop("No finite variance-gamma fit found reaches the likelihood of a normal limit.");
    case cppunivariate::VgStatus::ExponentialLimit:
      return stop("The variance-gamma likelihood has its supremum at a one-sided exponential limit.");
    case cppunivariate::VgStatus::InvalidArgument:
      return done(reject("VG requires alpha > abs(beta), lambda > 0 and positive controls."));
    case cppunivariate::VgStatus::InvalidInput:
      return done(failure("VG requires nonempty finite data.",{}));
    case cppunivariate::VgStatus::Budget: return stop("VG exhausted its work budget. Increase iterlim.");
    case cppunivariate::VgStatus::IterationFailure: return stop("VG did not converge. Increase iterlim.");
    case cppunivariate::VgStatus::Unresolved: return stop("The conditional VG likelihood is unresolved.");
    case cppunivariate::VgStatus::NumericalFailure: return stop("VG could not establish numerical accuracy.");
    case cppunivariate::VgStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"lambda",r.lambda},{"alpha",r.alpha},{"beta",r.beta},{"mu",r.mu}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
