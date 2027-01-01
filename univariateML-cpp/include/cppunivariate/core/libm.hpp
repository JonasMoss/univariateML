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
//           in every version. The long double lgamma is accurate;
//   fma     is emulated by MinGW (the toolchain of R on Windows) and is then
//           not exact: fma(a,b,-a*b) is wrong for one product in ten. Residual
//           arithmetic and the certificates built on it need the exact value.
//
// Use libm::pow, libm::lgamma and libm::fma throughout the core. Use libm::exp
// where a search starts at log(denorm_min) or where a subnormal result must not
// vanish.
#pragma once
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <algorithm>
#include <limits>
#include <type_traits>

namespace cppunivariate {
namespace libm {
// Correctly rounded fma without hardware support. Compiled everywhere so that
// the tests can compare them with a correct std::fma.
namespace software {
#ifdef __SIZEOF_INT128__
struct Binary64 {
  std::uint64_t mantissa;  // in [2^52, 2^53)
  int exponent;            // |x| = mantissa * 2^exponent
  bool negative;
  explicit Binary64(double x) {  // finite and nonzero
    int shift = 0;
    if (std::abs(x) < DBL_MIN) { x *= 0x1p54; shift = 54; }
    std::uint64_t bits;
    std::memcpy(&bits, &x, sizeof bits);
    negative = bits >> 63;
    exponent = static_cast<int>(bits >> 52 & 2047) - 1075 - shift;
    mantissa = (bits & ((std::uint64_t(1) << 52) - 1)) | std::uint64_t(1) << 52;
  }
};
inline double fma(double x, double y, double z) {
  if (!std::isfinite(x) || !std::isfinite(y) || x == 0 || y == 0) return x * y + z;
  if (!std::isfinite(z)) return z;  // x * y may overflow to the other infinity
  if (z == 0) {
    const double product = x * y;
    return product == 0 ? product : product + z;
  }
  using Wide = unsigned __int128;
  const Binary64 a(x), b(y), c(z);
  // Shift right, keeping any lost bits as a set last bit (round to odd).
  const auto sticky = [](Wide v, int n) -> Wide {
    if (n <= 0) return v;
    if (n >= 128) return v != 0;
    return v >> n | Wide((v & ((Wide(1) << n) - 1)) != 0);
  };
  // product < 2^126 and its last 20 bits are zero. addend < 2^126. Bits are
  // lost only from a term too small for the difference to cancel.
  Wide product = Wide(a.mantissa) * b.mantissa << 20, addend = c.mantissa;
  int exponent = a.exponent + b.exponent - 20;
  const int distance = c.exponent - exponent;
  if (distance > 72) {
    addend <<= 72;
    product = sticky(product, distance - 72);
    exponent = c.exponent - 72;
  } else if (distance >= 0) addend <<= distance;
  else addend = sticky(addend, -distance);
  bool negative = a.negative != b.negative;
  Wide sum;
  if (negative == c.negative) sum = product + addend;
  else if (product >= addend) sum = product - addend;
  else { sum = addend - product; negative = c.negative; }
  if (sum == 0) return 0;
  const std::uint64_t high = static_cast<std::uint64_t>(sum >> 64);
  const int length = high ? 128 - __builtin_clzll(high) : 64 - __builtin_clzll(static_cast<std::uint64_t>(sum));
  // Round once, to the last place of the result, also when it is subnormal.
  int last = exponent + length - 53;
  if (last < -1074) last = -1074;
  const int drop = last - exponent;
  std::uint64_t rounded;
  if (drop <= 0) { rounded = static_cast<std::uint64_t>(sum); last = exponent; }
  else if (drop > length) rounded = 0;
  else {
    rounded = static_cast<std::uint64_t>(sum >> drop);
    const Wide rest = sum & ((Wide(1) << drop) - 1), half = Wide(1) << (drop - 1);
    if (rest > half || (rest == half && (rounded & 1))) ++rounded;
  }
  const double magnitude = std::ldexp(static_cast<double>(rounded), last);
  return negative ? -magnitude : magnitude;
}
#endif
#if LDBL_MANT_DIG == 64
// Boldo and Melquiond (2008): an exact product and sum, with the two smallest
// terms added by rounding to odd. Results below LDBL_MIN can round twice.
inline long double fma(long double x, long double y, long double z) {
  if (!std::isfinite(x) || !std::isfinite(y) || x == 0 || y == 0) return x * y + z;
  if (!std::isfinite(z)) return z;  // x * y may overflow to the other infinity
  if (z == 0) {
    const long double product = x * y;
    return product == 0 ? product : product + z;
  }
  struct Pair { long double value, error; };
  const auto two_sum = [](long double a, long double b) {
    const long double s = a + b, t = s - a;
    return Pair{s, (a - (s - t)) + (b - t)};
  };
  // Scale the factors to [1/2, 1), out of reach of overflow and underflow.
  int ex, ey, ez;
  x = std::frexp(x, &ex);
  y = std::frexp(y, &ey);
  const long double fraction = std::frexp(z, &ez);
  const int exponent = ex + ey;
  if (ez - exponent > 200) return z;
  z = std::ldexp(fraction, std::max(ez - exponent, -400));
  const auto split = [](long double a) {
    const long double c = 4294967297.0L * a, high = c - (c - a);
    return Pair{high, a - high};
  };
  const long double p = x * y;
  const Pair u = split(x), v = split(y);
  const long double q = ((u.value * v.value - p) + u.value * v.error + u.error * v.value) + u.error * v.error;
  const Pair t = two_sum(z, q), s = two_sum(p, t.value);
  Pair rest = two_sum(t.error, s.error);
  if (rest.error != 0) {
    std::uint64_t mantissa;
    std::memcpy(&mantissa, &rest.value, sizeof mantissa);
    if (!(mantissa & 1))
      rest.value = std::nextafter(rest.value, rest.error > 0 ? std::numeric_limits<long double>::infinity()
                                                            : -std::numeric_limits<long double>::infinity());
  }
  return std::ldexp(s.value + rest.value, exponent);
}
#endif
}  // namespace software

template <class A, class B, class C>
inline auto fma(A a, B b, C c) -> decltype(std::fma(a, b, c)) {
#if defined(__MINGW32__) && defined(__x86_64__)
  using Result = decltype(std::fma(a, b, c));
#ifdef __FMA__
  if constexpr (std::is_same<Result, double>::value) return std::fma(a, b, c);
#endif
  return software::fma(static_cast<Result>(a), static_cast<Result>(b), static_cast<Result>(c));
#else
  return std::fma(a, b, c);
#endif
}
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
