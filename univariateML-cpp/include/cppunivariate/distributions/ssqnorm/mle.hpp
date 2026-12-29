#pragma once
#include "dpqr.hpp"
#include "../../core/outcome.hpp"
#include "../../core/span.hpp"

namespace cppunivariate {
enum class SsqnormStatus { Ok, InvalidInput, InvalidArgument, Unbounded, NumericalFailure };
struct SsqnormResult {
  double mu = NAN, sigma = NAN, logLik = NAN;
  SsqnormStatus status = SsqnormStatus::NumericalFailure;
};

inline FitOutcome outcome(const SsqnormResult& r) {
  switch (r.status) {
    case SsqnormStatus::Ok: return FitOutcome::singleton(true);
    case SsqnormStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case SsqnormStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case SsqnormStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    default: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
}

inline SsqnormResult ssqnorm_mle(span x, double mu = NAN, double sigma = NAN) {
  SsqnormResult r;
  if ((!std::isnan(mu) && !std::isfinite(mu)) ||
      (!std::isnan(sigma) && !(sigma > 0 && std::isfinite(sigma)))) {
    r.status = SsqnormStatus::InvalidArgument;
    return r;
  }
  if (x.empty()) {
    r.status = SsqnormStatus::InvalidInput;
    return r;
  }
  bool pole = std::isnan(mu);
  for (double v : x) {
    if (!std::isfinite(v)) {
      r.status = SsqnormStatus::InvalidInput;
      return r;
    }
    pole = pole || v == mu;
  }
  // The location can approach any datum. At an exact hit the density
  // itself is infinite, including with both parameters held.
  if (pole) {
    r.status = SsqnormStatus::Unbounded;
    return r;
  }
  namespace tw = special::two_word;
  if (std::isnan(sigma)) {
    // The likelihood is strictly concave in inverse scale. Form the
    // mean absolute distance in common binary units before rounding.
    int exponent = std::numeric_limits<double>::min_exponent -
                   std::numeric_limits<double>::digits;
    for (double v : x) {
      const ssqnorm_detail::Distance d(v,mu);
      exponent = std::max(exponent, std::ilogb(d.value) + int(d.halved));
    }
    tw::Number sum{0,0};
    for (double v : x) {
      const ssqnorm_detail::Distance d(v,mu);
      sum = tw::add(sum,{std::ldexp(d.value,int(d.halved)-exponent),0});
    }
    const double mean = tw::divide(sum,{double(x.size()),0}).high;
    sigma = std::ldexp(mean,exponent);
    if (!std::isfinite(sigma) || std::abs(std::ldexp(sigma,-exponent)-mean) > 1e-10*mean)
      return r;
  }
  tw::Number ll{0,0};
  for (double v : x)
    ll = tw::add(ll,{distributions::dssqnorm(v,mu,sigma,true),0});
  if (!std::isfinite(ll.high)) return r;
  r.mu = mu;
  r.sigma = sigma;
  r.logLik = ll.high;
  r.status = SsqnormStatus::Ok;
  return r;
}
}  // namespace cppunivariate
