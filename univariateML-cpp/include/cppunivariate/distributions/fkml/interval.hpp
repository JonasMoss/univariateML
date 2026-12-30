#pragma once

#include <algorithm>
#include <array>
#include <cfenv>
#include <cmath>
#include <limits>

// Binary64 enclosures for the FKML likelihood. See dev/research/fkml/local_fit.md.
// Invalid operations propagate an empty interval. Every arithmetic result
// crosses a nextafter boundary before it enters the next operation.
namespace cppunivariate::fkml::proof {

inline bool supported() {
#if defined(__FAST_MATH__)
  return false;
#else
  return std::numeric_limits<double>::is_iec559 &&
         std::numeric_limits<double>::digits == 53 && std::fegetround() == FE_TONEAREST &&
         std::nextafter(0., 1.) > 0;
#endif
}

struct I {
  double l, h;
  I(double x = 0) : I(x, x) {}
  I(double a, double b) : l(a), h(b) {
    if (!(a <= b && std::isfinite(a) && std::isfinite(b))) l = h = NAN;
  }
  bool valid() const { return l <= h; }
  double mid() const { return l == h ? l : .5 * l + .5 * h; }
  double mag() const { return std::max(std::abs(l), std::abs(h)); }
};

inline I hull(double l, double h) {
  return {std::nextafter(l, -INFINITY), std::nextafter(h, INFINITY)};
}
inline I operator+(I x, I y) { return hull(x.l + y.l, x.h + y.h); }
inline I operator-(I x, I y) { return hull(x.l - y.h, x.h - y.l); }
inline I operator*(I x, I y) {
  if (!x.valid() || !y.valid()) return NAN;
  const auto products = {x.l * y.l, x.h * y.l, x.l * y.h, x.h * y.h};
  return hull(std::min(products), std::max(products));
}
inline I inv(I x) {
  if (!(x.l > 0)) return NAN;
  return hull(1 / x.h, 1 / x.l);
}
inline I operator/(I x, I y) { return x * inv(y); }
inline I sq(I x) { return x * x; }
inline I sym(double a) { return {-a, a}; }

inline const I logtwo{.6931471805599452, .6931471805599454};

inline I log_positive(double x) {
  if (!(x > 0 && std::isfinite(x))) return NAN;
  int e;
  const I m = std::frexp(x, &e);
  // Twice the atanh series with |z| <= 1/3. Bound the tail geometrically.
  const I z = (m - 1) / (m + 1), s = sq(z);
  I v = I(1) / 31;
  for (int i = 29; i > 0; i -= 2) v = I(1) / i + s * v;
  return 2 * z * v + e * logtwo + sym(1e-16);
}
inline I log_interval(I x) { return {log_positive(x.l).l, log_positive(x.h).h}; }

inline I ex(double x) {
  if (!(std::abs(x) < 60)) return NAN;
  const int k = static_cast<int>(std::round(x * 1.4426950408889634));
  const I r = x - k * logtwo;
  if (!(r.mag() < .36)) return NAN;
  I v = 1;
  for (int i = 14; i > 0; --i) v = 1 + v * r / i;
  return std::ldexp(1., k) * (v + sym(1e-17));
}
inline I expi(I x) { return {ex(x.l).l, ex(x.h).h}; }

typedef std::array<I, 4> V;
typedef std::array<V, 4> M;

}  // namespace cppunivariate::fkml::proof
