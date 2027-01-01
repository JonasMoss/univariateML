// Kumaraswamy distribution (extraDistr parameterisation).
// Parameters: a > 0, b > 0; support x in [0, 1].
//   f(x)   = a*b * x^(a-1) * (1 - x^a)^(b-1)
//   F(x)   = 1 - (1 - x^a)^b
//   F^-1(p)= (1 - (1-p)^(1/b))^(1/a)
// Sampler: inverse CDF on U ~ Uniform(0, 1).

#pragma once

#include "../../core/libm.hpp"
#include "../../special/tails.hpp"
#include <cmath>

namespace cppunivariate {
namespace distributions {

inline double dkumar(double x, double a, double b, bool log) {
  if (!(a > 0.0 && b > 0.0) || !std::isfinite(a) || !std::isfinite(b) ||
      std::isnan(x)) return special::kNaN;
  if (x < 0.0 || x > 1.0) return log ? special::kNegInf : 0.0;
  if (x == 0.0) {
    const double ld = a == 1.0 ? std::log(b) : (a < 1.0 ? special::kPosInf : special::kNegInf);
    return log ? ld : std::exp(ld);
  }
  if (x == 1.0) {
    const double ld = b == 1.0 ? std::log(a) : (b < 1.0 ? special::kPosInf : special::kNegInf);
    return log ? ld : std::exp(ld);
  }
  const double lx = std::log(x);
  const double ax = a * lx;
  // If a*log(x) leaves the normal range, log(1-x^a) ~ log(a)+log(-log(x)).
  const double lc = -ax < std::numeric_limits<double>::min() ? std::log(a) + std::log(-lx)
                             : special::log1mexp(ax);
  const double ld = std::log(a) + std::log(b) + (a-1.0)*lx + (b-1.0)*lc;
  return log ? ld : std::exp(ld);
}

inline double pkumar(double q, double a, double b, bool lower_tail,
                     bool log_p) {
  if (!(a > 0.0 && b > 0.0) || !std::isfinite(a) || !std::isfinite(b) ||
      std::isnan(q)) return special::kNaN;
  if (q <= 0.0 || q >= 1.0) return special::tail_probability(
      special::tails_from_log(special::kNegInf, q <= 0.0), lower_tail, log_p);
  const double lx = std::log(q);
  const double ax = a * lx;
  const double lc = -ax < std::numeric_limits<double>::min() ? std::log(a) + std::log(-lx)
                             : special::log1mexp(ax);
  // log(-log upper) retains x^a even when that power underflows.
  const double lv = std::log(b) + (ax < -36.0 ? ax : std::log(-lc));
  const double h = -lc >= std::numeric_limits<double>::min()
      ? -b * lc : std::exp(lv);
  const auto t = lv < -36.0 ? special::tails_from_log(lv, true)
                           : special::tails_from_log(-h, false);
  return special::tail_probability(t, lower_tail, log_p);
}

inline double qkumar(double p, double a, double b, bool lower_tail,
                     bool log_p) {
  if (!(a > 0.0 && b > 0.0) || !std::isfinite(a) || !std::isfinite(b)) return special::kNaN;
  const auto t = special::quantile_log_tails(p, lower_tail, log_p);
  if (!t.valid) return special::kNaN;
  if (t.lower == special::kNegInf) return 0.0;
  if (t.upper == special::kNegInf) return 1.0;
  // x^a = 1-exp(-v) with v = -log(upper)/b.
  const auto v = special::two_word::quotient(special::two_word::hazard(p, lower_tail, log_p), b);
  if (v.log.high < -80) return special::two_word::shifted_power(0, 1, v.log, a);
  // v>1500 gives a quantile rounded to 1 even for the smallest positive a.
  if (v.value.high > 1500.0) return 1.0;
  // exp(-v) may underflow before division by a brings the log quantile back.
  if (v.value.high > 600.0) return std::exp(-special::two_word::exp(
      special::two_word::negative(special::two_word::add(v.value, special::two_word::log(a)))).high);
  return special::two_word::shifted_power(0, 1, special::two_word::log1mexp(special::two_word::negative(v.value)), a);
}

template <typename Rng>
inline double rkumar(Rng &rng, double a, double b) {
  const double u = rng.runif(0.0, 1.0);
  return libm::pow(1.0 - libm::pow(1.0 - u, 1.0 / b), 1.0 / a);
}

} // namespace distributions
} // namespace cppunivariate
