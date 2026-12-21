// Common binary64 certificate primitives. See certification64.md.
#pragma once
#include <cfenv>
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#if defined(__SSE__)
#include <xmmintrin.h>
#endif
#if defined(__FAST_MATH__) || (defined(__FINITE_MATH_ONLY__) && __FINITE_MATH_ONLY__)
#error "Certification requires strict IEEE arithmetic"
#endif

namespace certified64 {
static_assert(std::numeric_limits<double>::is_iec559 &&
              std::numeric_limits<double>::digits == 53 &&
              sizeof(double) == sizeof(std::uint64_t), "binary64 required");

enum class Family { Weibull, Gumbel, Frechet, Logistic, LogLogistic, Normal, HalfNormal, Laplace };
enum class Free { Center, Spread, Shape };

inline bool supported_environment() {
  if (FLT_EVAL_METHOD != 0) return false;
#if defined(__SSE__)
  // Reject non-nearest MXCSR, flush-to-zero and denormals-are-zero.
  if ((_mm_getcsr() & 0xe040u) != 0) return false;
#else
  volatile double normal = std::numeric_limits<double>::min();
  volatile double half = normal * 0.5;
  if (half == 0 || half + half != normal) return false;
#endif
  return std::fegetround() == FE_TONEAREST;
}

struct DD {
  double hi, lo;
  constexpr DD(double h = 0, double l = 0) : hi(h), lo(l) {}
};

inline DD two_sum(double a, double b) {
  const double s = a+b, z = s-a;
  return {s,(a-(s-z))+(b-z)};
}

inline DD operator-(DD a) { return {-a.hi,-a.lo}; }

inline DD operator+(DD a, DD b) {
  const DD s = two_sum(a.hi,b.hi);
  return two_sum(s.hi,s.lo+(a.lo+b.lo));
}

inline DD operator-(DD a, DD b) { return a+(-b); }

inline DD operator*(DD a, DD b) {
  const double p = a.hi*b.hi;
  const double e = std::fma(a.hi,b.hi,-p);
  return two_sum(p,e+(a.hi*b.lo+a.lo*b.hi));
}

inline DD operator/(DD a, DD b) {
  const double q = a.hi/b.hi;
  const double rem = std::fma(-q,b.hi,a.hi)+(a.lo-q*b.lo);
  return two_sum(q,rem/b.hi);
}

inline DD scale(DD a, int k) {
  return {std::ldexp(a.hi,k),std::ldexp(a.lo,k)};
}

// A zero score from an inconclusive interval is Unknown. Equal requires proof.
enum class Sign { Below, Equal, Above, Unknown };

struct Cell {
  double candidate;
  bool even;

  bool contains(Sign lower, Sign upper) const {
    if (!std::isfinite(candidate)) return false;
    const bool negative_zero = candidate == 0 && std::signbit(candidate);
    return (lower == Sign::Above || (even && lower == Sign::Equal)) &&
           (upper == Sign::Below || (even && !negative_zero && upper == Sign::Equal));
  }

  // Signed distance to the adjacent float, including the virtual ±2^1024.
  double gap(bool upper) const {
    constexpr double largest = std::numeric_limits<double>::max();
    if (candidate == (upper ? largest : -largest)) return upper ? 0x1p971 : -0x1p971;
    return std::nextafter(candidate, upper ? INFINITY : -INFINITY)-candidate;
  }
};

inline Cell cell(double candidate) {
  std::uint64_t word;
  std::memcpy(&word, &candidate, sizeof word);
  return {candidate, (word & 1) == 0};
}

namespace detail {
// Compare an exact TwoSum residual with the signed half-gap. For the
// smallest spacing every nonzero sum is at least a whole gap from zero.
inline Sign compare(DD residual, double gap) {
  if (!std::isfinite(residual.hi) || !std::isfinite(residual.lo)) return Sign::Unknown;
  if (std::abs(gap) == std::numeric_limits<double>::denorm_min()) {
    if (residual.hi == 0) return gap > 0 ? Sign::Below : Sign::Above;
    return residual.hi < 0 ? Sign::Below : Sign::Above;
  }
  const double cut = gap/2;
  if (residual.hi != cut) return residual.hi < cut ? Sign::Below : Sign::Above;
  if (residual.lo == 0) return Sign::Equal;
  return residual.lo < 0 ? Sign::Below : Sign::Above;
}
}  // namespace detail

// The real target belongs to hi + lo + [-radius,radius].
// Test the entire enclosure against the cell of hi, without rounding its ends.
inline bool inside(DD center, double radius) {
  if (!supported_environment() || !std::isfinite(center.hi) ||
      !std::isfinite(center.lo) || !std::isfinite(radius) || radius < 0) return false;
  if (center.hi == 0)
    return !std::signbit(center.hi) && center.lo == 0 && radius == 0;
  const Cell c = cell(center.hi);
  return c.contains(detail::compare(two_sum(center.lo,-radius),c.gap(false)),
                    detail::compare(two_sum(center.lo, radius),c.gap(true)));
}
}  // namespace certified64
