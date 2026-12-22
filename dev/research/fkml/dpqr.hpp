#pragma once
#include <algorithm>
#include <cmath>
#include <limits>

// FKML fitted square. Scale multiplies the quantile. Extreme arguments
// rely on long double having wider range than double.
namespace cppunivariate {
namespace fkml_detail {
inline bool valid(double mu, double sigma, double a, double b) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma > 0 &&
         std::abs(a) <= 1 && std::abs(b) <= 1;
}

inline long double transform(long double lu, long double a) {
  return a == 0 ? lu : std::expm1(a * lu) / a;
}

inline long double complement(long double lu) {
  return lu < -0.693L ? std::log1p(-std::exp(lu)) : std::log(-std::expm1(lu));
}

// Split off the finite endpoint before its correction vanishes in expm1.
inline long double quantile(long double lu, long double lv, long double mu,
                            long double sigma, long double a, long double b) {
  if (a > 0 && a * lu < -1) {
    const long double endpoint = std::fma(a, mu, -sigma) / a;
    return std::fma(sigma, std::exp(a * lu) / a - transform(lv, b), endpoint);
  }
  return std::fma(sigma, transform(lu, a) - transform(lv, b), mu);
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
  const long double delta = x - mu;
  const long double z = delta / sigma;
  // Capture the low word of x-mu before testing the support boundary.
  const long double v = delta - x;
  const long double low = (x - (delta - v)) - (mu + v);
  const long double gap = a > 0 ? (std::fma(a, delta, sigma) + a * low) / sigma : 1;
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
    if (hi >= std::numeric_limits<long double>::max() / 2)
      return {left, -inf, -inf};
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
inline double qfkml(double p, double mu = 0, double sigma = 1,
                    double a = 0, double b = 0, bool lower = true, bool log = false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(p) ||
      (log ? p > 0 : (p < 0 || p > 1)))
    return std::numeric_limits<double>::quiet_NaN();
  const long double prob = p;
  const long double lu = log ? prob : std::log(prob);
  const long double lv = log ? fkml_detail::complement(lu) : std::log1p(-prob);
  const bool small = lu <= lv;
  const long double ls = small ? lu : lv;
  const long double ll = small ? lv : lu;
  return lower == small ? fkml_detail::quantile(ls, ll, mu, sigma, a, b)
                        : -fkml_detail::quantile(ls, ll, -mu, sigma, b, a);
}

inline double pfkml(double x, double mu = 0, double sigma = 1,
                    double a = 0, double b = 0, bool lower = true, bool log = false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  const auto result = fkml_detail::inverse(x, mu, sigma, a, b);
  const long double lu = result.log_small;
  if (lower == result.left) return log ? lu : std::exp(lu);
  return log ? fkml_detail::complement(lu) : -std::expm1(lu);
}

inline double dfkml(double x, double mu = 0, double sigma = 1,
                    double a = 0, double b = 0, bool log = false) {
  if (!fkml_detail::valid(mu, sigma, a, b) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  const auto ld = fkml_detail::inverse(x, mu, sigma, a, b).log_density;
  return log ? ld : std::exp(ld);
}

template<class RNG>
inline double rfkml(RNG& rng, double mu = 0, double sigma = 1,
                    double a = 0, double b = 0) {
  if (!fkml_detail::valid(mu, sigma, a, b))
    return std::numeric_limits<double>::quiet_NaN();
  return qfkml(rng.runif(0.0, 1.0), mu, sigma, a, b);
}
}  // namespace distributions
}  // namespace cppunivariate
