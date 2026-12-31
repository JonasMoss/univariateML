// Pareto and power with either endpoint orientation. See power64.md.
#pragma once
#include "kumar64.hpp"

namespace certified64::power {
enum class Family { Pareto, Power };
enum class Hold { Neither, Endpoint, Shape };

// The endpoint precedes the shape for both families. Retain the held
// coordinate exactly. For a free shape, log distances are in input order
// and their rational bounds share the denominator 2^precision.
struct Fit {
  Result<2> pair;
  unsigned precision = 0;
  std::vector<counts::nb::Bounds> logs = {};
};

namespace detail {
typedef counts::nb::Int Int;
typedef exact::Word Word;

inline bool positive(Word w) { return w > 0 && w < kumar::detail::infinity; }

// Input words are positive and finite. The ratio never passes through
// floating point, even for opposite extremes of the exponent range.
inline counts::nb::Rat ratio(Word x, Word endpoint) {
  const auto a = exact::unpack(std::max(x, endpoint));
  const auto b = exact::unpack(std::min(x, endpoint));
  return counts::nb::Rat(Int(a.mantissa) << (a.shift - b.shift), Int(b.mantissa));
}

inline Fit success(Word endpoint, Word shape) {
  return {{Status::Certified, std::array<double,2>{
      kumar::detail::value(endpoint), kumar::detail::value(shape)}}};
}
}  // namespace detail

inline Fit fit(cppunivariate::span xs, Family family, Hold hold, double fixed) {
  const auto w = exact::bits(fixed);
  if (xs.empty() || (hold != Hold::Neither && !detail::positive(w)))
    return {{Status::Invalid}};
  auto lo = exact::bits(xs[0]), hi = lo;
  for (double x : xs) {
    const auto u = exact::bits(x);
    if (!detail::positive(u)) return {{Status::Invalid}};
    lo = std::min(lo, u);
    hi = std::max(hi, u);
  }
  const bool pareto = family == Family::Pareto;
  const auto extreme = pareto ? lo : hi;
  if (hold == Hold::Shape) return detail::success(extreme, w);
  const auto endpoint = hold == Hold::Endpoint ? w : extreme;
  if (pareto ? endpoint > lo : endpoint < hi) return {{Status::Invalid}};
  if (lo == endpoint && hi == endpoint) return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};

  std::vector<counts::nb::Bounds> logs;
  logs.reserve(xs.size());
  for (unsigned bits = 128; bits <= 2048; bits *= 2) {
    logs.clear();
    counts::nb::Bounds sum{0, 0};
    for (double x : xs) {
      const auto u = exact::bits(x);
      auto b = counts::nb::log_bounds(detail::ratio(u, endpoint), bits);
      // Give the independent exponential check a little slack at each
      // nonzero distance. Include that slack in the rounding test too.
      if (u != endpoint) { --b.lo; ++b.hi; }
      sum.lo += b.lo;
      sum.hi += b.hi;
      logs.push_back(std::move(b));
    }
    if (sum.lo <= 0) continue;
    const detail::Int n = detail::Int(xs.size()) << bits;
    const auto shape = kumar::detail::nearest(n, sum.hi);
    if (!detail::positive(shape) || shape != kumar::detail::nearest(n, sum.lo)) continue;
    auto result = detail::success(endpoint, shape);
    result.precision = bits;
    result.logs = std::move(logs);
    return result;
  }
  return {{Status::Unresolved}};
}
}  // namespace certified64::power
