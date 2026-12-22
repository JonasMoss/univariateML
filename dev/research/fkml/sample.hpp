#pragma once

#include <cppunivariate/core/span.hpp>

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
#include <vector>

namespace cppunivariate {
namespace fkml {

// TASK-241 and TASK-276, all four coefficients free on [-1,1]^2.
// An existence decision certifies no numerical coefficients. The only
// solved fit here is represented exactly by its two uniform endpoints.
enum class SampleCase {
  invalid,
  unbounded,
  attained_subhalf,
  balanced_uniform,
  attained_half,
  needs_comparison
};

struct SampleDecision {
  SampleCase kind = SampleCase::invalid;
  std::size_t multiplicity = 0;
  double minimum = NAN;
  double maximum = NAN;
  double mode = NAN;  // First value of maximal multiplicity in sorted order.

  // For a unique half tie t = mode, the exact collapse ceiling is
  // (1/divisor)^multiplicity times the product of |x-t|^-2 over x != t.
  // A balanced pair has two such ties, with equal ceilings.
  int divisor = 0;
};

namespace sample_detail {

// The span uniform beats the ceiling if every off-tie distance d
// satisfies d/span > sqrt(1/divisor). Use the stronger rational bounds
// 3/4 and 3/8, respectively. Widen each arithmetic step by one floating
// point neighbour. Failed bounds (including overflow) prove nothing.
inline bool span_wins(double nearest, const SampleDecision &s) {
  if (!std::numeric_limits<double>::is_iec559) return false;
  const double width_hi = std::nextafter(s.maximum - s.minimum, INFINITY);
  if (!std::isfinite(width_hi)) return false;
  const double cutoff = s.divisor == 2 ? 0.75 : 0.375;
  return std::nextafter(nearest, 0.0) >=
         std::nextafter(cutoff * width_hi, INFINITY);
}

}  // namespace sample_detail

inline SampleDecision classify_sample(span x) {
  SampleDecision s;
  if (x.empty()) return s;
  for (double value : x)
    if (!std::isfinite(value)) return s;

  std::vector<double> sorted(x.begin(), x.end());
  std::sort(sorted.begin(), sorted.end());
  s.minimum = sorted.front();
  s.maximum = sorted.back();
  for (std::size_t i = 0; i < sorted.size();) {
    std::size_t j = i + 1;
    while (j < sorted.size() && sorted[j] == sorted[i]) ++j;
    if (j - i > s.multiplicity) {
      s.multiplicity = j - i;
      s.mode = sorted[i];
    }
    i = j;
  }

  const std::size_t other = x.size() - s.multiplicity;
  if (s.multiplicity > other) {
    s.kind = SampleCase::unbounded;
  } else if (s.multiplicity < other) {
    s.kind = SampleCase::attained_subhalf;
  } else {
    s.divisor = (s.mode == s.minimum || s.mode == s.maximum) ? 2 : 8;
    // In a balanced two-level sample the likelihood is a positive
    // integer power of the distinct-pair likelihood. Its unique maximizer
    // has a=b=1, mu=(min+max)/2, sigma=(max-min)/2 in real arithmetic.
    // Avoid rounding these into an infeasible or zero-width interval.
    if (sorted[other - 1] == s.minimum && sorted[other] == s.maximum) {
      s.kind = SampleCase::balanced_uniform;
    } else {
      double nearest = INFINITY;
      for (double value : x)
        if (value != s.mode)
          nearest = std::min(nearest, std::abs(value - s.mode));
      s.kind = sample_detail::span_wins(nearest, s)
                   ? SampleCase::attained_half
                   : SampleCase::needs_comparison;
    }
  }
  return s;
}

}  // namespace fkml
}  // namespace cppunivariate
