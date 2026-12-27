// Research pilot for a free shape1 with shape2 and scale held.
// Public order is shape1, shape2, scale.
#pragma once
#include "gamma64.hpp"

namespace certified64::trgamma {
enum class Family { Transformed, Inverse };
struct Fit {
  Result<3> result;
  gamma::Interval shape{0,0};
  unsigned bits = 0;
};

inline Fit fit(cppunivariate::span xs, Family family, double power, double scale) {
  namespace g = gamma::detail;
  if (xs.empty() || !g::valid(power) || !g::valid(scale)) return {{Status::Invalid}};
  for (double x : xs) if (!g::valid(x)) return {{Status::Invalid}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  const auto p = g::rational(power), c = g::rational(scale);
  for (g::Budget b : {g::Budget{160,256,72}, g::Budget{320,1024,88}, g::Budget{640,4096,132}}) {
    // The shape score is sign * p * mean(log(x/c)) - digamma(shape1).
    // Form x/c exactly, even when its binary64 quotient would overflow.
    g::Bounds total{0,0};
    for (double x : xs) {
      const auto z = g::logarithm(g::rational(x)/c,b.bits);
      total.lo += z.lo;
      total.hi += z.hi;
    }
    if (family == Family::Inverse) total = {-total.hi,-total.lo};
    const gamma::Rat factor = p/(g::Int(xs.size()) << b.bits);
    const g::Stats stats{{0,0}, {factor*total.lo,factor*total.hi}, false};
    const auto root = g::bracket(stats,b);
    if (!root) continue;
    const auto word = g::rounded(root->lo);
    if (word == g::infinity) return {{Status::OutOfRange}, *root, b.bits};
    if (word != g::rounded(root->hi)) continue;
    return {{Status::Certified, std::array<double,3>{g::value(word),power,scale}, word != 0},
            *root, b.bits};
  }
  return {{Status::Unresolved}};
}
}  // namespace certified64::trgamma
