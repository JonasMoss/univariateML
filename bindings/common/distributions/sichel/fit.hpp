#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/sichel/mle.hpp"

namespace umvl_binding {
inline FitResult fit_sichel(cppunivariate::ispan x,Held lambda_arg={}, Held chi_arg={}, Held psi_arg={},
    double tol=1e-10,int iterlim=200) {
  for (const Held& h : {lambda_arg,chi_arg,psi_arg})
    if (h.supplied && (h.length != 1 || !std::isfinite(h.value)))
      return invalid_argument(failure("Each held sichel parameter must be a finite scalar.",{}));
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::sichel_mle(x,value(lambda_arg),value(chi_arg),value(psi_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{
      {"lambda",lambda_arg.supplied},{"chi",chi_arg.supplied},{"psi",psi_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& msg) {
    return done(stop_failure(failure(msg,{}),r.stop_detail,outcome_payload(o),
                             {"lambda","chi","psi"}));
  };
  switch (r.status) {
    case cppunivariate::SichelStatus::InvalidArgument:
      return done(invalid_argument(failure("Sichel fitting requires chi > 0, psi > 0 and positive controls.",{})));
    case cppunivariate::SichelStatus::InvalidInput:
      return done(failure("Sichel fitting requires nonempty nonnegative integer data.",{}));
    case cppunivariate::SichelStatus::ZeroLimit:
      return stop("All-zero data have an unattained point-mass supremum. Use mlpois for the zero point mass.");
    case cppunivariate::SichelStatus::PoissonLimit:
      return stop(o.certified ? "The likelihood has its supremum at the Poisson limit. Use mlpois."
                             : "A numerical comparison selects the Poisson limit. Use mlpois.");
    case cppunivariate::SichelStatus::NbinomLimit:
      return stop(o.certified ? "The likelihood has its supremum at a negative binomial limit. Use mlnbinom."
                             : "A numerical comparison selects the negative binomial limit. Use mlnbinom.");
    case cppunivariate::SichelStatus::InvGammaLimit:
      return stop("A numerical comparison selects the Poisson-inverse-gamma limit.");
    case cppunivariate::SichelStatus::Budget:
      return stop("The sichel solver exhausted its budget. Increase iterlim.");
    case cppunivariate::SichelStatus::IterationFailure:
      return stop("The sichel solver did not converge. Increase iterlim.");
    case cppunivariate::SichelStatus::Unresolved:
      return stop("The sichel likelihood comparison is unresolved.");
    case cppunivariate::SichelStatus::NumericalFailure:
      return stop("The sichel fit could not establish numerical accuracy.");
    case cppunivariate::SichelStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"lambda",r.lambda},{"chi",r.chi},{"psi",r.psi}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
