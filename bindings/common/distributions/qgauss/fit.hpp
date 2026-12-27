#pragma once

#include "../../fit.hpp"
#include "cppunivariate/distributions/qgauss/dpqr.hpp"
#include "cppunivariate/distributions/qgauss/mle.hpp"
#include <cmath>

namespace umvl_binding {

inline FitResult fit_qgauss(cppunivariate::span x, Held mu = {}, Held sigma = {},
                            Held eta = {}, double tol = 1e-10, int iterlim = 200) {
  // NaN denotes a free parameter in the core. Reject explicitly supplied NaNs here.
  if (mu.supplied && (mu.length != 1 || !std::isfinite(mu.value)))
    return invalid_argument(failure("Held `mu` must be a finite number."));
  if (sigma.supplied && (sigma.length != 1 || !std::isfinite(sigma.value) || sigma.value <= 0))
    return invalid_argument(failure("Held `sigma` must be a positive finite number."));
  if (eta.supplied && (eta.length != 1 || !std::isfinite(eta.value)))
    return invalid_argument(failure("Held `eta` must be a finite number."));

  const auto result = cppunivariate::qgauss_mle(x, tol, iterlim, mu.supplied ? mu.value : NAN,
      sigma.supplied ? sigma.value : NAN, eta.supplied ? eta.value : NAN);
  const auto outcome = cppunivariate::outcome(result);
  const int status = static_cast<int>(result.status);
  const auto stop = [&](const std::string& reason) {
    return with_outcome(stop_failure(failure(reason), result.stop_detail,
        outcome_payload(outcome), {"mu", "sigma", "eta"}), outcome, status);
  };
  if (result.stop_detail.accuracy_stop != cppunivariate::AccuracyStop::None)
    return stop("The q-Gaussian fit could not establish the requested coefficient accuracy.");
  switch (result.status) {
    case cppunivariate::QgaussStatus::InvalidInput:
      return stop("The q-Gaussian fit requires a nonempty sample of finite values.");
    case cppunivariate::QgaussStatus::InvalidArgument:
      return stop("Invalid q-Gaussian coefficient or fitting control.");
    case cppunivariate::QgaussStatus::OutsideSupport:
      return stop("The held coefficients give no support with positive density at all observations.");
    case cppunivariate::QgaussStatus::SingularEndpoint:
      return stop("An observation at a support endpoint has infinite density at the held shape.");
    case cppunivariate::QgaussStatus::Unbounded:
      if (eta.supplied && eta.value < -1)
        return stop("The likelihood is unbounded as a support endpoint approaches an observation.");
      return stop("The likelihood is unbounded through scale collapse at a repeated or held location.");
    case cppunivariate::QgaussStatus::ScaleBoundary:
      return stop("The scale-zero supremum is unattained at every positive scale.");
    case cppunivariate::QgaussStatus::IterationFailure:
      return stop("The q-Gaussian solve failed to converge. Increasing `iterlim` may help.");
    case cppunivariate::QgaussStatus::NumericalFailure:
      return stop("Numerical failure in the q-Gaussian fit. No accurate estimate was established.");
    case cppunivariate::QgaussStatus::Unresolved:
      return stop("The q-Gaussian likelihood comparison is unresolved.");
    case cppunivariate::QgaussStatus::Budget:
      return stop("The q-Gaussian fit exhausted its work budget. Raising iterlim may resolve this stop.");
    case cppunivariate::QgaussStatus::Ok:
      break;
  }

  FitResult out;
  out.estimates = {{"mu", result.mu}, {"sigma", result.sigma}, {"eta", result.eta}};
  out.logLik = result.logLik;
  out.has_iterations = true;
  out.iterations = result.iterations;
  out.has_fixed = true;
  if (mu.supplied) out.fixed.push_back("mu");
  if (sigma.supplied) out.fixed.push_back("sigma");
  if (eta.supplied) out.fixed.push_back("eta");
  out.has_restricted = true;
  if (result.restricted & 16u) out.restricted.emplace_back("eta", "lower");
  if (result.restricted & 32u) out.restricted.emplace_back("eta", "upper");
  attach_maximizer_set(out, result.maximizers, "qgauss", [&](const auto& coefficients) {
    double ll = 0;
    for (double value : x)
      ll += cppunivariate::distributions::dqgauss(value, coefficients[0], coefficients[1],
                                                  coefficients[2], true);
    return ll;
  });
  return with_outcome(std::move(out), outcome, status);
}

}  // namespace umvl_binding
