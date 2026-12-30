#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/poilog/mle.hpp"

namespace umvl_binding {
inline FitResult fit_poilog(cppunivariate::ispan x,Held meanlog_arg={}, Held sdlog_arg={},
    double tol=1e-10,int iterlim=200) {
  for (const Held& h : {meanlog_arg,sdlog_arg})
    if (h.supplied && (h.length != 1 || !std::isfinite(h.value)))
      return invalid_argument(failure("Each held poilog parameter must be a finite scalar.",{}));
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::poilog_mle(x,value(meanlog_arg),value(sdlog_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{
      {"meanlog",meanlog_arg.supplied},{"sdlog",sdlog_arg.supplied}};
  const auto done=[&](FitResult result) {
    return with_outcome(std::move(result),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& msg) {
    return done(stop_failure(failure(msg,{}),r.stop_detail,outcome_payload(o),
                             {"meanlog","sdlog"}));
  };
  switch (r.status) {
    case cppunivariate::PoilogStatus::InvalidArgument:
      return done(invalid_argument(failure("Poisson-lognormal fitting requires sdlog >= 0 and positive controls.",{})));
    case cppunivariate::PoilogStatus::InvalidInput:
      return done(failure("Poilog fitting requires nonempty nonnegative integer data.",{}));
    case cppunivariate::PoilogStatus::ZeroLimit:
      return stop("All-zero data have an unattained point-mass supremum. Use mlpois for the zero point mass.");
    case cppunivariate::PoilogStatus::Unattained:
      return stop("For these all-zero counts at fixed meanlog, the supremum is not attained as sdlog diverges.");
    case cppunivariate::PoilogStatus::IterationFailure:
      return stop("The poilog solver did not converge. Increase iterlim.");
    case cppunivariate::PoilogStatus::Unresolved:
      return stop("The poilog likelihood comparison is unresolved.");
    case cppunivariate::PoilogStatus::NumericalFailure:
      return stop("The poilog fit could not establish numerical accuracy.");
    case cppunivariate::PoilogStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"meanlog",r.meanlog},{"sdlog",r.sdlog}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
