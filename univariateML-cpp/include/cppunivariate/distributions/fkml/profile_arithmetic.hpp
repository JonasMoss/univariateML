#pragma once
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate::fkml::profile {

// Arithmetic and series bounds from dev/research/fkml/exclusion.md.
// The many profile bounds use the cheaper widened series on coarse
// cells and outward-rounded Horner steps near the solution.
//
// Invalid operations invalidate the entire current attempt. A nested
// attempt may be discarded only if its parent keeps the original cover.
// Save and restore both flags on every exit, including nested calls.
inline thread_local bool valid = true;
inline thread_local bool precise = false;
struct Attempt {
  bool previous_valid = valid, previous_precision = precise;
  explicit Attempt(bool fine) {
    valid = true;
    precise = fine;
  }
  ~Attempt() {
    valid = previous_valid;
    precise = previous_precision;
  }
  Attempt(const Attempt&) = delete;
  Attempt& operator=(const Attempt&) = delete;
};

inline bool check(bool condition) {
  if (!condition) valid = false;
  return condition;
}

inline double up(double x) {
  const double y = x + (std::abs(x) * 3e-16 + 1e-280);
  if (!check(std::isfinite(y))) return 0;
  return y;
}
inline double dn(double x) { return -up(-x); }
struct I {
  double l, h;
  I(double x = 0) : l(x), h(x) { if (!check(std::isfinite(x))) l = h = 0; }
  I(double a, double b) : l(a), h(b) { if (!check(a <= b && std::isfinite(a) && std::isfinite(b))) l = h = 0; }
  double mid() const { return (l + h) * .5; }
  double rad() const { return up(.5 * up(h - l)); }
  double mag() const { return std::max(std::abs(l), std::abs(h)); }
};
inline I hull(double x, double y) { return {dn(x), up(y)}; }
inline I operator+(I x, I y) { return hull(x.l + y.l, x.h + y.h); }
inline I operator-(I x, I y) { return hull(x.l - y.h, x.h - y.l); }
inline I operator*(I x, I y) {
  double a = x.l * y.l, b = x.h * y.l, c = x.l * y.h, d = x.h * y.h;
  return hull(std::min(std::min(a, b), std::min(c, d)), std::max(std::max(a, b), std::max(c, d)));
}
inline I inv(I x) {
  if (!check(x.l > 0)) return {};
  return hull(1 / x.h, 1 / x.l);
}
inline I operator/(I x, I y) { return x * inv(y); }
inline I sq(I x) { return x * x; }
inline I sym(double a) { return {-a, a}; }
inline const I logtwo{.6931471805599452, .6931471805599454};
inline I logp(double x) {
  if (!check(x > 1e-60 && x <= 1)) return {};
  int e;
  double m = std::frexp(x, &e);
  // m in [.5,1), |z|<=1/3
  if (precise) {
    I z = (I(m) - 1) / (I(m) + 1), s = z * z, v = I(1) / 31;
    for (int i = 29; i > 0; i -= 2)
      v = I(1) / i + s * v;
    return 2 * z * v + e * logtwo + sym(1e-16);
  }
  double z = (m - 1) / (m + 1), s = z * z, v = 1. / 31;
  for (int i = 29; i > 0; i -= 2)
    v = 1. / i + s * v;
  double w = 2 * z * v + e * .69314718055994530942;
  return {w - 1e-12, w + 1e-12};
}
inline I ln(I x) { return {logp(x.l).l, logp(x.h).h}; }
inline I ex(double x) {
  if (!check(std::abs(x) < 60)) return {};
  int k = int(std::round(x * 1.4426950408889634));
  if (!check(std::abs(k) <= 87)) return {};
  if (precise) {
    I r = x - k * logtwo;
    if (!check(r.mag() < .36)) return {};
    I v = 1;
    for (int i = 14; i > 0; --i)
      v = 1 + v * r / i;
    return std::ldexp(1., k) * (v + sym(1e-17));
  }
  double r = x - k * .69314718055994530942;
  if (!check(std::abs(r) < .36)) return {};
  double v = 1;
  for (int i = 14; i > 0; --i)
    v = 1 + v * r / i;
  double w = std::ldexp(v, k);
  return {w * (1 - 1e-12), w * (1 + 1e-12)};
}
inline I expi(I x) { return {ex(x.l).l, ex(x.h).h}; }
typedef std::array<I, 4> V;
typedef std::array<V, 4> M;

// (u^a-1)/a and its first two shape derivatives, including a=0.
struct Primitive {
  I q, first, second;
  Primitive(I L, I a) {
    I t = a * L;
    I moments[3]{};
    if (t.mag() <= (precise ? 2 : .125)) {
      I term = 1;
      for (int j = 0; j <= (precise ? 28 : 12); ++j) {
        for (int k = 0; k < 3; ++k)
          moments[k] = moments[k] + term / (j + k + 1);
        term = term * t / (j + 1);
      }
      for (auto &v : moments)
        v = v + sym(1e-20);
    } else {
      I e = expi(t);
      auto divide = [&](I z) { return t.l > 0 ? z / t : (0 - z) / (0 - t); };
      moments[0] = divide(e - 1);
      for (int k = 1; k <= 2; ++k)
        moments[k] = divide(e - k * moments[k - 1]);
    }
    q = L * moments[0];
    first = sq(L) * moments[1];
    second = L * sq(L) * moments[2];
  }
};

inline double primitive(double u, double a) { return a == 0 ? std::log(u) : std::expm1(a * std::log(u)) / a; }

// Numerical inversion supplies just a trial point. The residual and
// derivative bounds enclose the root for every parameter in the box.
inline I probability(I z, I a, I b) {
  double lo = 0, hi = 1;
  for (int k = 0; k < 75; ++k) {
    double p = (lo + hi) * .5;
    if (primitive(p, a.mid()) - primitive(1 - p, b.mid()) < z.mid())
      lo = p;
    else
      hi = p;
  }
  I p = (lo + hi) * .5;
  I residual = Primitive(ln(p), a).q - Primitive(ln(1 - p), b).q - z;
  I u = p - residual * I(0, .5);
  if (!check(u.l > 0 && u.h < 1)) return {};
  for (int k = 0; k < 2; ++k) {
    I path(std::min(p.l, u.l), std::max(p.h, u.h));
    I D = expi((a - 1) * ln(path)) + expi((b - 1) * ln(1 - path));
    I refined = p - residual / D;
    u = I(std::max(u.l, refined.l), std::min(u.h, refined.h));
  }
  return u;
}


inline I log_positive(double t) {
  if (!check(t > 0 && std::isfinite(t))) return {};
  int e;
  double m = std::frexp(t, &e);
  return logp(m) + e * logtwo;
}
inline I log_interval(I t) { return {log_positive(t.l).l, log_positive(t.h).h}; }

}  // namespace cppunivariate::fkml::profile
