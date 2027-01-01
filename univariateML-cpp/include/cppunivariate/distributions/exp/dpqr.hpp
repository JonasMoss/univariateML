// Exponential distribution (rate parameterisation).
//
// Single parameter: rate > 0. Support: x >= 0.
//   f(x; rate)      = rate * exp(-rate * x)
//   F(x; rate)      = 1 - exp(-rate * x)
//   F^{-1}(p; rate) = -log1p(-p) / rate
//
// Sampler: inverse CDF on U ~ Uniform(0, 1). Matches the same
// inverse-CDF pattern as the other lightweight distributions in
// cppunivariate.

#pragma once

#include "../../core/libm.hpp"
#include "../../special/tails.hpp"

#include <cmath>
#include <limits>

namespace cppunivariate {
namespace distributions {

inline double dexp(double x, double rate, bool log) {
  if (!(rate>0 && std::isfinite(rate))) return special::kNaN;
  if (std::isnan(x)) return special::kNaN;
  if (x<0 || x==special::kPosInf) return log ? special::kNegInf : 0;
  if (log) return libm::fma(-rate,x,std::log(rate));
  // exp(-h) amplifies the rounding of h=rate*x, so carry its residual.
  const double h=rate*x, e=std::exp(-h), f=rate*libm::fma(-e,libm::fma(rate,x,-h),e);
  if (e>=std::numeric_limits<double>::min() && f>=std::numeric_limits<double>::min()) return f;
  return std::exp(libm::fma(-rate,x,std::log(rate)));
}

inline double pexp(double q, double rate, bool lower_tail, bool log_p) {
  if (!(rate>0 && std::isfinite(rate))) return special::kNaN;
  if (std::isnan(q)) return special::kNaN;
  if (q<=0) return special::tail_probability(special::tails_from_log(special::kNegInf,true),lower_tail,log_p);
  // exp(-h) amplifies the rounding of h=rate*q, so carry its residual.
  const double h=rate*q, e=std::exp(-h);
  const double E=e>0 ? libm::fma(-e,libm::fma(rate,q,-h),e) : e;
  return special::hazard_probability(h,E,std::log(rate)+std::log(q),false,lower_tail,log_p);
}

inline double qexp(double p, double rate, bool lower_tail, bool log_p) {
  if (!(rate>0 && std::isfinite(rate))) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  const double h=-t.upper;
  if (h>=std::numeric_limits<double>::min()) return h/rate;
  const double lh=t.lower < -0.6931471805599453 ? special::log_neg_log1mexp(t.lower) : std::log(-t.upper);
  return std::exp(lh-std::log(rate));
}

template <typename Rng>
inline double rexp(Rng &rng, double rate) {
  const double u = rng.runif(0.0, 1.0);
  return -std::log1p(-u) / rate;
}

}  // namespace distributions
}  // namespace cppunivariate
