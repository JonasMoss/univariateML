// Endpoint certificates for continuous and discrete uniform fits.
#pragma once
#include "cppunivariate/core/span.hpp"
#include <array>
#include <cstdint>
#include <optional>

namespace certified64::uniform {
enum class Hold { Neither, Lower, Upper };
enum class Status { Certified, Invalid, Incompatible, Unbounded };

template<class T>
struct Result {
  Status status;
  std::optional<std::array<T,2>> endpoints = std::nullopt;
};

namespace detail {
typedef std::uint64_t Word;
constexpr Word sign = Word(1) << 63;

// Ignore the sign of zero, reject nonfinite words and compare numerically
// even when the floating-point environment flushes subnormals.
inline bool normalize(Word& v) {
  if (v == sign) v = 0;
  return (v & ~sign) < UINT64_C(0x7ff0000000000000);
}
inline Word key(Word v) { return v & sign ? ~v : (v | sign); }

inline bool normalize(std::int64_t&) { return true; }
inline std::int64_t key(std::int64_t v) { return v; }

template<class T>
inline Result<T> fit(cppunivariate::basic_span<T> xs, Hold hold, T fixed, bool continuous) {
  if (xs.empty() || (hold != Hold::Neither && !normalize(fixed))) return {Status::Invalid};
  T lo = xs[0];
  if (!normalize(lo)) return {Status::Invalid};
  T hi = lo;
  for (std::size_t i = 1; i < xs.size(); ++i) {
    T x = xs[i];
    if (!normalize(x)) return {Status::Invalid};
    if (key(x) < key(lo)) lo = x;
    if (key(x) > key(hi)) hi = x;
  }
  if (hold == Hold::Lower) {
    if (key(lo) < key(fixed)) return {Status::Incompatible};
    lo = fixed;
  } else if (hold == Hold::Upper) {
    if (key(fixed) < key(hi)) return {Status::Incompatible};
    hi = fixed;
  }
  if (continuous && lo == hi) return {Status::Unbounded};
  return {Status::Certified, std::array<T,2>{lo,hi}};
}
}  // namespace detail

// Continuous inputs and outputs are raw IEEE 754 binary64 words.
inline Result<std::uint64_t> continuous(cppunivariate::basic_span<std::uint64_t> xs,
                                        Hold hold = Hold::Neither, std::uint64_t fixed = 0) {
  return detail::fit(xs, hold, fixed, true);
}

inline Result<std::int64_t> discrete(cppunivariate::basic_span<std::int64_t> xs,
                                     Hold hold = Hold::Neither, std::int64_t fixed = 0) {
  return detail::fit(xs, hold, fixed, false);
}
}  // namespace certified64::uniform
