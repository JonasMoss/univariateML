#pragma once

#include "endpoint_certificate.hpp"

namespace cppunivariate::fkml {

// A local result certifies coefficient accuracy only. Searching over
// all better shape peaks is a separate step. The search and the local
// verification share a single count of likelihood or derivative passes.
inline FitResult checked_search(span x, const Holds& h, double tol, int maxit,
                                proof::LocalProof& bounds) {
  if (!proof::supported()) return {FitStatus::failed};
  auto fit = fit_restricted(x, h, tol, maxit);
  if (fit.status != FitStatus::uncertified) return fit;
  const double witness = fit.loglik;
  if (x.size() <= 10000 &&
      (proof::span_uniform(x, h, fit, tol, maxit, bounds) ||
       proof::single_contact(x, h, fit, tol, maxit, bounds, false) ||
       proof::single_contact(x, h, fit, tol, maxit, bounds, true) ||
       proof::polish(x, h, fit, tol, maxit, bounds))) {
    // Resolving a different face must not throw away a better witness.
    if (fit.loglik >= witness - 1e-10 * std::max(1., std::abs(witness))) return fit;
  }
  FitResult failure{fit.evaluations >= maxit ? FitStatus::budget : FitStatus::failed};
  failure.evaluations = fit.evaluations;
  return failure;
}

inline FitResult checked_search(span x, const Holds& h = {}, double tol = 1e-10,
                                int maxit = 50000) {
  proof::LocalProof bounds;
  return checked_search(x, h, tol, maxit, bounds);
}

}  // namespace cppunivariate::fkml
