#pragma once
#include "../../core/libm.hpp"
#include "../llogis/dpqr.hpp"
#include "../../special/tails.hpp"
#include <cmath>
namespace cppunivariate { namespace distributions {
inline double dinvburr(double x, double shape1, double shape2, double scale, bool log) {
  if (!(shape1 > 0.0 && std::isfinite(shape1) && shape2 > 0.0 && std::isfinite(shape2) && scale > 0.0 && std::isfinite(scale)) || std::isnan(x)) return special::kNaN;
  if (x < 0.0 || x == special::kPosInf) return log ? special::kNegInf : 0.0;
  if (x == 0.0) {
    const double power = libm::fma(shape1,shape2,-1);
    if (power < 0.0) return special::kPosInf;
    if (power > 0.0) return log ? special::kNegInf : 0.0;
    const double ld = std::log(shape1) + std::log(shape2) - std::log(scale);
    return log ? ld : std::exp(ld);
  }
  const double ratio = special::log_positive_ratio(scale, x);
  const double z = shape2 * ratio;
  // Retain log(shape1 * log1p(exp(z))) even if exp(z) underflows.
  const double h = std::exp(std::log(shape1) + special::log_softplus_product(shape2, ratio));
  const double ld = std::log(shape1) + std::log(shape2) - h
      - special::softplus(-z) - std::log(x);
  return log ? ld : std::exp(ld);
}
inline double pinvburr(double q, double shape1, double shape2, double scale, bool lower_tail, bool log_p) {
  if (!(shape1 > 0.0 && std::isfinite(shape1) && shape2 > 0.0 && std::isfinite(shape2) && scale > 0.0 && std::isfinite(scale)) || std::isnan(q)) return special::kNaN;
  if (q <= 0.0) return special::tail_probability(special::tails_from_log(special::kNegInf, true), lower_tail, log_p);
  const double ratio = special::log_positive_ratio(scale, q);
  const double lh = std::log(shape1) + special::log_softplus_product(shape2, ratio);
  const double u = q == special::kPosInf ? 0 : special::ratio_power(scale, q, shape2);
  const double h = shape1 * std::log1p(u);
  if (std::isnormal(u) && std::isnormal(h)) return special::hazard_probability(
      h, special::power_tail_exp(u, shape1), lh, true, lower_tail, log_p);
  const auto t = special::tails_from_log_hazard(lh, true);
  return special::tail_probability(t, lower_tail, log_p);
}
inline double qinvburr(double p, double shape1, double shape2, double scale, bool lower_tail, bool log_p) {
  if (!(shape1 > 0.0 && std::isfinite(shape1) && shape2 > 0.0 && std::isfinite(shape2) && scale > 0.0 && std::isfinite(scale))) return special::kNaN;
  const auto t = special::quantile_log_tails(p, lower_tail, log_p);
  if (!t.valid) return special::kNaN;
  if (t.lower == special::kNegInf) return 0.0;
  if (t.upper == special::kNegInf) return special::kPosInf;
  if (shape1 == 1) return special::two_word::shifted_power(0, scale, special::two_word::log_odds(p, lower_tail, log_p), shape2);
  // x = scale*(exp(h/shape1)-1)^(-1/shape2) with h = -log(lower).
  const auto v = special::two_word::quotient(special::two_word::hazard(p, !lower_tail, log_p), shape1);
  return special::two_word::shifted_expm1_power(0, scale, v, -shape2);
}
template <typename Rng>
inline double rinvburr(Rng &rng, double shape1, double shape2, double scale) {
  const double u = rng.runif(0.0, 1.0);
  return scale * libm::pow(libm::pow(u, -1.0 / shape1) - 1.0, -1.0 / shape2);
}

} }
