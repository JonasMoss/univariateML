#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/gig/mle.hpp"

namespace umvl_binding {

inline FitResult fit_gig(cppunivariate::span x,Held lambda_arg={},Held chi_arg={},
    Held psi_arg={},double tol=1e-10,int iterlim=200) {
  const auto reject = [](const std::string& text) { return invalid_argument(failure(text,{})); };
  for (const Held& h : {lambda_arg,chi_arg,psi_arg})
    if (h.supplied && (h.length != 1 || !std::isfinite(h.value)))
      return reject("Each held GIG parameter must be a finite scalar.");
  const auto value = [](Held h) { return h.supplied ? h.value : NAN; };
  const auto r = cppunivariate::gig_mle(x,value(lambda_arg),value(chi_arg),
                                       value(psi_arg),tol,iterlim);
  const auto o = cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"lambda",lambda_arg.supplied},
      {"chi",chi_arg.supplied},{"psi",psi_arg.supplied}};
  const auto done = [&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop = [&](const std::string& msg) {
    return done(stop_failure(failure(msg,{}),r.stop_detail,outcome_payload(o),
                             {"lambda","chi","psi"}));
  };
  switch (r.status) {
    case cppunivariate::GigStatus::InvalidArgument:
      return done(reject("GIG fitting requires chi > 0, psi > 0 and positive controls."));
    case cppunivariate::GigStatus::InvalidInput:
      return done(failure("GIG fitting requires nonempty finite positive data.",{}));
    case cppunivariate::GigStatus::Unbounded:
      return stop("The GIG likelihood is unbounded on this constant sample.");
    case cppunivariate::GigStatus::GammaLimit:
      return stop("The likelihood has its supremum at a gamma limit. Use mlgamma.");
    case cppunivariate::GigStatus::InvGammaLimit:
      return stop("The likelihood has its supremum at an inverse gamma limit. Use mlinvgamma.");
    case cppunivariate::GigStatus::Unresolved:
      return stop("The GIG likelihood comparison is unresolved.");
    case cppunivariate::GigStatus::IterationFailure:
      return stop("The GIG solver did not converge. Increase iterlim.");
    case cppunivariate::GigStatus::NumericalFailure:
      return stop("The GIG fit could not establish numerical accuracy.");
    case cppunivariate::GigStatus::Ok: break;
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
}  // namespace umvl_binding
