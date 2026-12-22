// Beta distribution: scalar d/p/q/r.
// Parameters: shape1 > 0, shape2 > 0; support x in [0, 1].
//   f(x)    = x^(shape1-1) * (1-x)^(shape2-1) / B(shape1, shape2)
//   F(x)    = I_x(shape1, shape2)             (regularised incomplete beta)
// Sampler: gamma-ratio: g1 / (g1 + g2),
//   g1 ~ Gamma(shape1, 1), g2 ~ Gamma(shape2, 1).

#pragma once

#include "../../special/constants.hpp"
#include "../../special/special.hpp"
#include "../../special/beta_tails.hpp"

#include <cmath>

namespace cppunivariate {
namespace distributions {


inline double dbeta(double x, double shape1, double shape2, bool log) {
  if (!(shape1 > 0 && shape2 > 0) || !std::isfinite(shape1) ||
      !std::isfinite(shape2) || std::isnan(x)) return special::kNaN;
  double ld;
  if (x < 0 || x > 1 || std::isinf(x)) ld = special::kNegInf;
  else if (x == 0) ld = shape1 == 1 ? std::log(shape2) :
      (shape1 < 1 ? special::kPosInf : special::kNegInf);
  else if (x == 1) ld = shape2 == 1 ? std::log(shape1) :
      (shape2 < 1 ? special::kPosInf : special::kNegInf);
  else ld = special::beta_log_density_positive(x,shape1,shape2);
  return log ? ld : std::exp(ld);
}
inline double pbeta(double q, double shape1, double shape2, bool lower_tail,
                    bool log_p) {
  if (!(shape1 > 0 && shape2 > 0) || !std::isfinite(shape1) ||
      !std::isfinite(shape2) || std::isnan(q)) return special::kNaN;
  if (q <= 0 || q >= 1) return special::tail_probability(
      special::tails_from_log(special::kNegInf,q <= 0),lower_tail,log_p);
  const bool small_lower = q <= 0.5;
  const auto small = small_lower ? missing_detail::Number{q,0} : special::compensated_log::sum(1,-q);
  if (small.high >= 1e-305) {
    const double value = missing_detail::beta_tail(small,small_lower,shape1,shape2).probability(lower_tail,log_p);
    if (!std::isnan(value)) return value;
  }
  if (small_lower && std::log(q)+std::log1p(shape2) < -40) {
    const double value = missing_detail::beta_leading_tail(special::compensated_log::logarithm(q),
        true,shape1,shape2).probability(lower_tail,log_p);
    if (value <= (log_p ? 0 : 1)) return value;
  }
  const double lp = missing_detail::beta_log(std::log(q),std::log1p(-q),
                                            shape1,shape2,lower_tail);
  return log_p ? lp : std::exp(lp);
}
inline double qbeta(double p, double shape1, double shape2, bool lower_tail,
                    bool log_p) {
  if (!(shape1 > 0 && shape2 > 0) || !std::isfinite(shape1) ||
      !std::isfinite(shape2)) return special::kNaN;
  const auto tails = special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  double t;
  if (!missing_detail::symmetric_beta_logit_quantile(p,shape1,shape2,lower_tail,log_p,t))
    return missing_detail::beta_lower_coordinate(missing_detail::beta_polish(
        missing_detail::beta_logit_q(log_p ? p : std::log(p),shape1,shape2,lower_tail),
        missing_detail::beta_target(p,lower_tail,log_p),shape1,shape2));
  return std::exp(-missing_detail::softplus(-t));
}

template <typename Rng>
inline double rbeta(Rng &rng, double shape1, double shape2) {
  const double g1 = rng.rgamma(shape1, 1.0);
  const double g2 = rng.rgamma(shape2, 1.0);
  return g1 / (g1 + g2);
}

}  // namespace distributions
}  // namespace cppunivariate
