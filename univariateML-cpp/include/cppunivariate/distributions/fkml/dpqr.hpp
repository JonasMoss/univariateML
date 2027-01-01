#pragma once
#include "../../core/libm.hpp"
#include "coordinates.hpp"
#include <algorithm>
#include <cmath>
#include <limits>

// FKML fitted square. Scale multiplies the quantile. Log-domain branches
// also cover platforms with binary64 long double.
namespace cppunivariate {
namespace fkml_detail {
inline bool valid(double mu, double sigma, double a, double b) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma > 0 &&
         std::abs(a) <= 1 && std::abs(b) <= 1;
}

inline long double transform(long double lu, long double a) {
  return a == 0 || std::abs(a * lu) < 1e-30L ? lu : std::expm1(a * lu) / a;
}

inline long double complement(long double lu) {
  return lu < -0.693L ? std::log1p(-std::exp(lu)) : std::log(-std::expm1(lu));
}

// Split off the finite endpoint before its correction vanishes in expm1.
inline long double quantile(long double lu, long double lv, long double mu,
                            long double sigma, long double a, long double b) {
  if (a < 0 && a * lu > 600) {
    // A huge unscaled power can still be finite after multiplication.
    const long double ld = std::log(sigma) + a * lu - std::log(-a);
    return 2 * (mu / 2 - std::exp(ld - std::log(2.0L)));
  }
  if (a < 0 && lu < -1e30L && !std::isfinite(transform(lu, a))) {
    const long double ld = std::log(sigma) + std::log(std::expm1(a * lu)) - std::log(-a);
    return 2 * (mu / 2 - std::exp(ld - std::log(2.0L)));
  }
  if (a > 0 && a * lu < -1) {
    const long double endpoint = libm::fma(a, mu, -sigma) / a;
    if (endpoint == 0 && a * lu < -600)
      return std::exp(std::log(mu) + a * lu) + std::exp(std::log(sigma) + lu);
    if (!std::isfinite(endpoint))
      return libm::fma(sigma, transform(lu, a) - transform(lv, b), mu);
    return libm::fma(sigma, std::exp(a * lu) / a - transform(lv, b), endpoint);
  }
  return libm::fma(sigma, transform(lu, a) - transform(lv, b), mu);
}

struct Inverse {
  bool left;
  long double log_small;
  long double log_density;
};

// Reflect observations above the median to invert only the smaller tail.
inline Inverse inverse(long double x, long double mu, long double sigma,
                       long double a, long double b) {
  const long double inf = std::numeric_limits<long double>::infinity();
  if (std::isinf(x)) return {x < 0, -inf, -inf};
  const long double half = std::log(2.0L);
  const bool left = x <= quantile(-half, -half, mu, sigma, a, b);
  if (!left) {
    x = -x;
    mu = -mu;
    std::swap(a, b);
  }
  if (!std::isfinite(x - mu) && sigma >= 2 * std::numeric_limits<long double>::min()) {
    auto reduced = inverse(x / 2, mu / 2, sigma / 2, a, b);
    reduced.log_density -= half;
    return reduced;
  }
  const long double delta = x - mu;
  const long double z = delta / sigma;
  if (!std::isfinite(z) && a < 0) {
    // q(exp(-t)) = -(exp(|a| t)-1)/|a| + O(exp(-t)).
    // Here t exceeds 700, so the opposite tail term is negligible.
    const long double log_abs = std::isfinite(delta) ? std::log(-delta)
        : std::log(mu / 2 - x / 2) + half;
    const long double w = std::log(-a) + log_abs - std::log(sigma);
    const long double t = (w > 40 ? w : std::log1p(std::exp(w))) / -a;
    return {left, -t, -std::log(sigma) - (1 - a) * t};
  }
  if (!std::isfinite(delta)) return {left, -inf, -inf};
  // Capture the low word of x-mu before testing the support boundary.
  const long double v = delta - x;
  const long double low = (x - (delta - v)) - (mu + v);
  const long double residual = a > 0 ? libm::fma(a, delta, sigma) + a * low : sigma;
  const long double gap = residual / sigma;
  if (residual > 0 && gap < std::numeric_limits<long double>::min()) {
    // gap = exp(-a*t) + a*exp(-t)*(1+O(exp(-t))).
    const long double target = std::log(sigma) - std::log(residual);
    long double t = target / a;
    for (int k = 0; k < 6; ++k)
      t = (target + std::log1p(a * std::exp(-(1 - a) * t))) / a;
    const long double l = (1 - a) * t;
    return {left, -t, -std::log(sigma) - l - std::log1p(std::exp(-l))};
  }
  if (gap <= 0)
    return {left, -inf, gap == 0 && a == 1 ? -half - std::log(sigma) : -inf};

  // In t = -log(u), compare 1+a*q near the finite endpoint and q itself
  // elsewhere to avoid cancellation when the shape approaches zero.
  const auto above = [=](long double t) {
    const long double other = transform(complement(-t), b);
    return gap < 0.5L ? std::exp(-a * t) - a * other > gap
                      : transform(-t, a) - other > z;
  };
  long double lo = half, hi = 1;
  while (above(hi)) {
    lo = hi;
    if (hi >= std::numeric_limits<long double>::max() / 2) {
      hi = std::numeric_limits<long double>::max();
      if (above(hi)) return {left, -inf, -inf};
      break;
    }
    hi *= 2;
  }
  for (int i = 0; i < std::numeric_limits<long double>::digits; ++i) {
    const long double mid = lo + (hi - lo) / 2;
    if (mid == lo || mid == hi) break;
    if (above(mid)) lo = mid;
    else hi = mid;
  }
  const long double t = lo + (hi - lo) / 2;
  const long double l = (1 - a) * t;
  const long double r = (b - 1) * complement(-t);
  const long double log_d = std::max(l, r) + std::log1p(std::exp(-std::abs(l - r)));
  return {left, -t, -std::log(sigma) - log_d};
}
}  // namespace fkml_detail

namespace distributions {
inline double qfkml(double p, double mu=0, double sigma=1,
                    double a=0, double b=0, bool lower_tail=true, bool log_p=false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(p) ||
      (log_p ? p > 0 : (p < 0 || p > 1)))
    return std::numeric_limits<double>::quiet_NaN();
  if (!log_p && p == 0.5)
    return libm::fma(sigma, fkml::coordinates_detail::shift(a, b), mu);
  const long double prob = p;
  const long double lu = log_p ? prob : std::log(prob);
  const long double lv = log_p ? fkml_detail::complement(lu) : std::log1p(-prob);
  const bool small = lu <= lv;
  const long double ls = small ? lu : lv;
  const long double ll = small ? lv : lu;
  return lower_tail == small ? fkml_detail::quantile(ls, ll, mu, sigma, a, b)
                        : -fkml_detail::quantile(ls, ll, -mu, sigma, b, a);
}

inline double pfkml(double q, double mu=0, double sigma=1,
                    double a=0, double b=0, bool lower_tail=true, bool log_p=false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(q))
    return std::numeric_limits<double>::quiet_NaN();
  const auto result = fkml_detail::inverse(q, mu, sigma, a, b);
  const long double lu = result.log_small;
  if (lower_tail == result.left) return log_p ? lu : std::exp(lu);
  return log_p ? fkml_detail::complement(lu) : -std::expm1(lu);
}

inline double dfkml(double x, double mu=0, double sigma=1,
                    double a=0, double b=0, bool log=false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  const auto ld = fkml_detail::inverse(x, mu, sigma, a, b).log_density;
  return log ? ld : std::exp(ld);
}

template<class RNG>
inline double rfkml(RNG& rng, double mu=0, double sigma=1,
                    double a=0, double b=0) {
  if (!fkml_detail::valid(mu, sigma, a, b))
    return std::numeric_limits<double>::quiet_NaN();
  return qfkml(rng.runif(0.0, 1.0), mu, sigma, a, b);
}
}  // namespace distributions
}  // namespace cppunivariate
