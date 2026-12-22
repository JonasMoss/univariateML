#pragma once
#include "../llogis/dpqr.hpp"
#include "../../special/tails.hpp"
#include <cmath>
namespace cppunivariate { namespace distributions {
inline double dinvburr(double x, double shape1, double shape2, double scale, bool log) {
  if (!(shape1 > 0.0 && std::isfinite(shape1) && shape2 > 0.0 && std::isfinite(shape2) && scale > 0.0 && std::isfinite(scale)) || std::isnan(x)) return special::kNaN;
  if (x < 0.0 || x == special::kPosInf) return log ? special::kNegInf : 0.0;
  if (x == 0.0) {
    const double power = std::fma(shape1,shape2,-1);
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
  if(shape1==1) return qllogis(p,shape2,scale,lower_tail,log_p);
  const auto t = special::quantile_log_tails(p, lower_tail, log_p);
  if (!t.valid) return special::kNaN;
  if (t.lower == special::kNegInf) return 0.0;
  if (t.upper == special::kNegInf) return special::kPosInf;
  if (std::isnormal(t.lower)) {
    const double u = special::root_excess(p, t.lower, lower_tail && !log_p, shape1);
    // Near u=1 a small shape2 amplifies the rounding of u; logs keep it.
    if (std::isnormal(u) && (shape2 >= 1 || std::abs(std::log(u)) > 0.5)) {
      const double w = special::root_power(u, -shape2);
      if (std::isnormal(w) && std::isnormal(scale * w)) return scale * w;
    }
  }
  const double lv = (t.upper < -0.6931471805599453 ? special::log_neg_log1mexp(t.upper) : std::log(-t.lower)) - std::log(shape1);
  // Above v=36, log(expm1(v)) rounds to v; divide before v can overflow.
  const double displacement = lv > std::log(36.0)
      ? std::exp(lv - std::log(shape2)) : special::log_expm1_from_log(lv) / shape2;
  return special::scaled_exp(scale, -displacement);
}
template <typename Rng>
inline double rinvburr(Rng &rng, double shape1, double shape2, double scale) {
  const double u = rng.runif(0.0, 1.0);
  return scale * std::pow(std::pow(u, -1.0 / shape1) - 1.0, -1.0 / shape2);
}

} }
