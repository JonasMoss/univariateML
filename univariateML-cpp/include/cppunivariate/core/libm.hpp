// The maths functions that are wrong on Windows. Elsewhere these are std::.
//
// MinGW takes double exp and pow from Microsoft's C runtime, and the long
// double functions and lgamma from mingw-w64. Against high-precision references
// (dev/validation/windows-libm.py):
//   exp     returns 0 where the result rounds to denorm_min, in ucrtbase
//           10.0.20348 and 10.0.22621 (Server 2022, Windows 11 22H2);
//   pow     has relative errors up to 6e-10 for a base just below 1, in the
//           same versions. The long double pow multiplies repeatedly for an
//           integer exponent and loses digits for a large one;
//   lgamma  overflows for subnormal arguments and loses digits near its zeros,
//           in every version. The long double lgamma is accurate.
//
// Use libm::pow and libm::lgamma throughout the core. Use libm::exp where a
// search starts at log(denorm_min) or where a subnormal result must not vanish.
#pragma once
#include <cmath>
#include <limits>
#include <type_traits>

namespace cppunivariate {
namespace libm {
template <class T>
inline auto exp(T x) -> decltype(std::exp(x)) {
  const auto value = std::exp(x);
#ifdef __MINGW32__
  // exp(x) rounds to denorm_min, not 0, above log(denorm_min/2).
  if constexpr (std::is_same<decltype(value), const double>::value)
    if (value == 0 && x > -745.13321910194122) return std::numeric_limits<double>::denorm_min();
#endif
  return value;
}
template <class A, class B>
inline auto pow(A a, B b) -> decltype(std::pow(a, b)) {
#ifdef __MINGW32__
  // a-1 is exact here. A base of 1 must stay exact for an infinite exponent.
  if (a > 0.9 && a < 1.1 && a != 1)
    return static_cast<decltype(std::pow(a, b))>(std::exp(
        static_cast<long double>(b) * std::log1p(static_cast<long double>(a) - 1)));
#endif
  return std::pow(a, b);
}
template <class T>
inline auto lgamma(T x) -> decltype(std::lgamma(x)) {
#ifdef __MINGW32__
  return static_cast<decltype(std::lgamma(x))>(std::lgamma(static_cast<long double>(x)));
#else
  return std::lgamma(x);
#endif
}
} // namespace libm
} // namespace cppunivariate
