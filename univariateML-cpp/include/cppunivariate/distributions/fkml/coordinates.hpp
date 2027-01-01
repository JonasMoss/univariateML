#pragma once

#include "../../core/libm.hpp"
#include <cmath>
#include <optional>

namespace cppunivariate {
namespace fkml {

// Both coordinate systems share a and b. Scale multiplies the FKML quantile.
struct LocationScale { double mu, sigma; };
struct MedianIQR { double median, iqr; };

namespace coordinates_detail {
struct Standard { long double median, iqr; };

// Divided difference of T_a(1/2) and T_b(1/2). Direct subtraction
// loses the location shift for adjacent shapes. Both series arguments
// have magnitude below 0.7, with omitted terms smaller than 1e-27.
inline long double shift(long double a, long double b) {
  const long double h = std::log(2.0L);
  const long double x = -a * h, y = -b * h;
  long double sum = 0.5L, divided = 1, power = 1, factor = 0.5L;
  for (int n = 2; n <= 24; ++n) {
    power *= y;
    divided = x * divided + power;
    factor /= n + 1;
    sum += divided * factor;
  }
  return (a - b) * (h * h * sum);
}

inline Standard standard(double a, double b) {
  // Integral of u^(t-1) from l to r, continuous at t = 0.
  const auto integral = [](long double l, long double r, long double t) {
    const long double w = std::log(r / l);
    return std::abs(t) < 1e-30L ? w : std::exp(t * std::log(l)) * std::expm1(t * w) / t;
  };
  return {shift(a, b),
          integral(.25L, .75L, a) + integral(.25L, .75L, b)};
}

inline bool valid(double x, double s, double a, double b) {
  return std::isfinite(x) && std::isfinite(s) && s > 0 &&
         std::abs(a) <= 1 && std::abs(b) <= 1;
}
}

inline std::optional<LocationScale> from_median_iqr(MedianIQR input, double a, double b) {
  if (!coordinates_detail::valid(input.median, input.iqr, a, b)) return std::nullopt;
  const auto q = coordinates_detail::standard(a, b);
  const long double scale = input.iqr / q.iqr;
  const LocationScale out{static_cast<double>(libm::fma(-scale, q.median, input.median)),
                          static_cast<double>(scale)};
  if (!coordinates_detail::valid(out.mu, out.sigma, a, b)) return std::nullopt;
  return out;
}

inline std::optional<MedianIQR> to_median_iqr(LocationScale input, double a, double b) {
  if (!coordinates_detail::valid(input.mu, input.sigma, a, b)) return std::nullopt;
  const auto q = coordinates_detail::standard(a, b);
  const MedianIQR out{static_cast<double>(libm::fma(q.median, input.sigma, input.mu)),
                      static_cast<double>(input.sigma * q.iqr)};
  if (!coordinates_detail::valid(out.median, out.iqr, a, b)) return std::nullopt;
  return out;
}

}
}
