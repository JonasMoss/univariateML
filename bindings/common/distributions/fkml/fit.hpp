#pragma once

#include "../../fit.hpp"
#include "cppunivariate/distributions/fkml/mle.hpp"

namespace umvl_binding {

inline FitResult fit_fkml(cppunivariate::span x, Held mu = {}, Held sigma = {},
                          Held a = {}, Held b = {}, double tol = 1e-10, int iterlim = 2000) {
  for (const auto& item : {mu, sigma, a, b})
    if (item.supplied && (item.length != 1 || !std::isfinite(item.value)))
      return invalid_argument(failure("Held FKML coefficients must be finite numbers."));
  if (sigma.supplied && !(sigma.value > 0))
    return invalid_argument(failure("Held `sigma` must be positive."));
  if ((a.supplied && std::abs(a.value) > 1) || (b.supplied && std::abs(b.value) > 1))
    return invalid_argument(failure("Held FKML shapes must lie in [-1, 1]."));
  const auto r = cppunivariate::fkml_mle(x, tol, iterlim, mu.supplied ? mu.value : NAN,
      sigma.supplied ? sigma.value : NAN, a.supplied ? a.value : NAN, b.supplied ? b.value : NAN);
  const auto outcome = cppunivariate::outcome(r);
  const int status = static_cast<int>(r.status);
  const auto stop = [&](const std::string& reason) {
    return with_outcome(stop_failure(failure(reason), r.stop_detail, outcome_payload(outcome),
                                     {"mu", "sigma", "a", "b"}), outcome, status);
  };
  switch (r.status) {
    case cppunivariate::FkmlStatus::InvalidInput:
      return stop("The FKML fit requires a nonempty finite sample.");
    case cppunivariate::FkmlStatus::InvalidArgument:
      return stop("Invalid FKML fitting control or held coefficient.");
    case cppunivariate::FkmlStatus::OutsideSupport:
      return stop("The held FKML coefficients preclude positive density at every observation.");
    case cppunivariate::FkmlStatus::Unsupported:
      return stop("The FKML search supports at most 10000 observations.");
    case cppunivariate::FkmlStatus::Unbounded:
      return stop("The FKML likelihood is unbounded through scale collapse.");
    case cppunivariate::FkmlStatus::Unresolved:
      return stop("The FKML collapse or contact comparison is unresolved.");
    case cppunivariate::FkmlStatus::Budget:
      return stop("The FKML fit exhausted its work budget. Raising iterlim may resolve this stop.");
    case cppunivariate::FkmlStatus::NumericalFailure:
      return stop("The FKML fit could not verify the requested coefficient accuracy.");
    case cppunivariate::FkmlStatus::Ok: break;
  }
  FitResult out;
  out.estimates = {{"mu", r.mu}, {"sigma", r.sigma}, {"a", r.a}, {"b", r.b}};
  out.logLik = r.logLik;
  out.has_iterations = true;
  out.iterations = r.iterations;
  out.has_fixed = true;
  if (mu.supplied) out.fixed.push_back("mu");
  if (sigma.supplied) out.fixed.push_back("sigma");
  if (a.supplied) out.fixed.push_back("a");
  if (b.supplied) out.fixed.push_back("b");
  out.has_restricted = true;
  if (!a.supplied && std::abs(r.a) == 1)
    out.restricted.emplace_back("a", r.a < 0 ? "lower" : "upper");
  if (!b.supplied && std::abs(r.b) == 1)
    out.restricted.emplace_back("b", r.b < 0 ? "lower" : "upper");
  out.extra.emplace_back("certified", r.certified);
  attach_maximizer_set(out, r.maximizers, "fkml", [&](const auto& p) {
    double ll = 0;
    for (double y : x)
      ll += cppunivariate::distributions::dfkml(y, p[0], p[1], p[2], p[3], true);
    return ll;
  });
  return with_outcome(std::move(out), outcome, status);
}

}  // namespace umvl_binding
