#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/pgw/dpqr.hpp"
#include "cppunivariate/distributions/pgw/mle.hpp"

namespace umvl_binding {

inline FitResult fit_pgw(cppunivariate::span x, Held scale = {}, Held shape = {},
                         Held exponent = {}, double tol = 1e-10, int iterlim = 200) {
  for (const auto& h : {scale,shape,exponent})
    if (h.supplied && (h.length != 1 || !(h.value>0 && std::isfinite(h.value))))
      return invalid_argument(failure("Held scale, shape and exponent must be positive and finite."));

  const auto r = cppunivariate::pgw_mle(x,tol,iterlim,scale.supplied ? scale.value : NAN,
      shape.supplied ? shape.value : NAN,exponent.supplied ? exponent.value : NAN);
  const auto o = cppunivariate::outcome(r);
  const int status = static_cast<int>(r.status);
  const auto stop = [&](const std::string& reason) {
    return with_outcome(stop_failure(failure(reason),r.stop_detail,outcome_payload(o),
                        {"scale","shape","exponent"}),o,status);
  };
  if (r.stop_detail.accuracy_stop != cppunivariate::AccuracyStop::None)
    return stop("The PGW fit cannot attain the requested coefficient accuracy.");
  switch (r.status) {
    case cppunivariate::PgwStatus::InvalidInput:
      return stop("The PGW fit requires nonempty, finite, strictly positive data.");
    case cppunivariate::PgwStatus::InvalidArgument:
      return stop("The PGW coefficients, tol and iterlim must be positive and finite.");
    case cppunivariate::PgwStatus::Unbounded:
      return stop("The PGW likelihood is unbounded as the shape increases on this constant sample.");
    case cppunivariate::PgwStatus::ThresholdBoundary:
      if (r.stop_detail.limit_coef.size()==3 && r.stop_detail.limit_coef[2]<0)
        return stop("The PGW supremum is a lower-threshold conditional Weibull limit. Each observation at the held threshold contributes a factor of one half.");
      return stop("The PGW supremum is a lower-threshold conditional Weibull limit as shape tends to infinity.");
    case cppunivariate::PgwStatus::PowerGompertzBoundary:
      return stop("The PGW supremum is a power-transformed Gompertz limit as exponent tends to infinity.");
    case cppunivariate::PgwStatus::Budget:
      return stop("The PGW comparison exhausted its work budget. Raising iterlim may help.");
    case cppunivariate::PgwStatus::Unresolved:
      return stop("The PGW comparison between finite fits and boundary likelihoods is unresolved.");
    case cppunivariate::PgwStatus::IterationFailure:
      return stop("The PGW solve failed to converge. Increasing iterlim may help.");
    case cppunivariate::PgwStatus::NumericalFailure:
      return stop("The PGW fit could not represent the coefficients or likelihood accurately.");
    case cppunivariate::PgwStatus::Ok:
      break;
  }
  FitResult out;
  out.estimates = {{"scale",r.scale},{"shape",r.shape},{"exponent",r.exponent}};
  out.logLik = r.logLik;
  out.has_iterations = out.has_fixed = true;
  out.iterations = r.iterations;
  if (scale.supplied) out.fixed.push_back("scale");
  if (shape.supplied) out.fixed.push_back("shape");
  if (exponent.supplied) out.fixed.push_back("exponent");
  return with_outcome(std::move(out),o,status);
}

}  // namespace umvl_binding
