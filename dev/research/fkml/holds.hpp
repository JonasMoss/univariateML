#pragma once

#include "sample.hpp"
#include <cppunivariate/core/fixed_uint.hpp>
#include <cmath>
#include <cstdint>
#include <limits>
#include <optional>

namespace cppunivariate {
namespace fkml {

// Empty fields are free FKML coordinates. The shape square applies even
// when a shape is held. See subsets.md for the mathematical decision rule.
struct Holds {
  std::optional<double> mu, sigma, a, b;
};

enum class HoldCase { invalid, infeasible, attained, unbounded, needs_comparison };

struct HoldDecision {
  HoldCase kind = HoldCase::invalid;
  // A collapse witness for unbounded, or a critical level to investigate
  // for needs_comparison. A second critical level is possible for a pair.
  double level = NAN;
};

namespace holds_detail {

// Each finite double is an integer in units of 2^-1074. Every comparison
// below sums at most four products of three such integers. At most one
// operand per product is an observation/scale (< 2^1024) or count, and
// the others have magnitude <= 1. Thus each signed subtotal is bounded
// by 2^(3222 + 1024 + 2), within the 4288 bits reserved here.
static_assert(std::numeric_limits<double>::is_iec559 &&
              std::numeric_limits<double>::digits == 53 &&
              std::numeric_limits<double>::max_exponent == 1024 &&
              std::numeric_limits<std::size_t>::digits <= 64);
typedef fixed_uint::Magnitude<67> UInt;

inline UInt magnitude(double x) {
  UInt value;
  if (x == 0) return value;
  int exp;
  const auto mantissa = static_cast<std::uint64_t>(
      std::ldexp(std::frexp(std::abs(x), &exp), 53));
  const int shift = exp + 1074 - 53;
  // For subnormals the low -shift bits of the normalized mantissa vanish.
  if (shift < 0) value.deposit(mantissa >> (-shift), 0);
  else value.deposit(mantissa, shift);
  return value;
}

inline UInt count(std::size_t n) {
  UInt value;
  value.deposit(n, 1074);
  return value;
}

struct Sum {
  UInt positive, negative;

  void add(bool minus, const UInt& x, double a, double b = 1) {
    const auto term = fixed_uint::multiply(fixed_uint::multiply(x, magnitude(a)), magnitude(b));
    auto& target = minus ? negative : positive;
    for (std::size_t i = 0; i < term.word.size(); ++i) target.add(i, term.word[i]);
  }

  void add(double x, double a, double b = 1) {
    add(x < 0, magnitude(x), a, b);
  }

  int sign() const { return fixed_uint::compare(positive, negative); }
};

// Test sigma >= shape * (centre - minimum), with equality allowed
// only for unit shape. Use negated observations for the right edge.
inline bool within(double minimum, double centre, double sigma, double shape) {
  if (shape <= 0) return true;
  Sum slack;
  slack.add(sigma, 1);
  slack.add(minimum, shape);
  slack.add(-centre, shape);
  const int sign = slack.sign();
  return sign > 0 || (sign == 0 && shape == 1);
}

inline bool feasible(double xmin, double xmax, const Holds& h) {
  const double a = h.a.value_or(0), b = h.b.value_or(0);
  if (h.mu)
    return within(xmin, *h.mu, *h.sigma, a) && within(-xmax, -*h.mu, *h.sigma, b);
  if (a <= 0 || b <= 0) return true;
  // A free location exists iff the two bounds overlap.
  Sum overlap;
  overlap.add(*h.sigma, a);
  overlap.add(*h.sigma, b);
  overlap.add(xmin, a, b);
  overlap.add(-xmax, a, b);
  const int sign = overlap.sign();
  return sign > 0 || (sign == 0 && a == 1 && b == 1);
}

inline int collapse_sign(std::size_t left, std::size_t ties, std::size_t right,
                         const Holds& h) {
  // Multiply the exponent by AB > 0, omitting unoccupied sides.
  const double A = left ? -h.a.value_or(-1) : 1;
  const double B = right ? -h.b.value_or(-1) : 1;
  if (A <= 0 || B <= 0) return 1;  // Excluded collapse, zero limiting height.
  Sum exponent;
  exponent.add(false, count(left), B);
  exponent.add(false, count(right), A);
  exponent.add(true, count(ties), A, B);
  return exponent.sign();
}

}  // namespace holds_detail

// A positive finite maximizer is guaranteed by attained. No coefficients
// or uniqueness are certified by this decision. The all-held case is
// evaluation, not one of the 15 supported fits.
inline HoldDecision classify_holds(span x, const Holds& h = {}) {
  if (x.empty() || (h.mu && h.sigma && h.a && h.b) ||
      (h.mu && !std::isfinite(*h.mu)) ||
      (h.sigma && !(std::isfinite(*h.sigma) && *h.sigma > 0)) ||
      (h.a && !(std::abs(*h.a) <= 1)) || (h.b && !(std::abs(*h.b) <= 1)))
    return {};
  const auto sample = classify_sample(x);
  if (sample.kind == SampleCase::invalid) return {};
  if (h.sigma)
    return {holds_detail::feasible(sample.minimum, sample.maximum, h)
                ? HoldCase::attained : HoldCase::infeasible};
  if (!h.mu && !h.a && !h.b) {
    if (sample.kind == SampleCase::unbounded) return {HoldCase::unbounded, sample.mode};
    if (sample.kind == SampleCase::needs_comparison)
      return {HoldCase::needs_comparison, sample.mode};
    return {HoldCase::attained};
  }

  // A_j <= 1 implies h_t >= n-2k. Only half ties and strict majorities
  // can compete. A second eligible level requires a balanced pair.
  if (sample.multiplicity < x.size() - sample.multiplicity)
    return {HoldCase::attained};
  HoldDecision result{HoldCase::attained};
  const int candidates = sample.kind == SampleCase::balanced_uniform ? 2 : 1;
  for (int i = 0; i < candidates; ++i) {
    const double t = i == 0 ? sample.mode : sample.maximum;
    if (h.mu && *h.mu != t) continue;
    std::size_t left = 0, right = 0;
    for (double y : x) {
      left += y < t;
      right += y > t;
    }
    const int sign = holds_detail::collapse_sign(left, x.size() - left - right, right, h);
    if (sign < 0) return {HoldCase::unbounded, t};
    if (sign == 0) result = {HoldCase::needs_comparison, t};
  }
  return result;
}

}  // namespace fkml
}  // namespace cppunivariate
