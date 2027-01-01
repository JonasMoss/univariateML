// Conditional score equations and brackets derived in
// dev/research/evaluations/2026-12-28-hyperbolic-theory.md.
#pragma once

#include "../../core/libm.hpp"
#include "../../core/span.hpp"
#include "../../core/precision.hpp"
#include "../../special/bessel_k01.hpp"
#include <algorithm>
#include <cmath>

namespace cppunivariate { namespace hyperbolic_fit_detail {

struct Sum {
  ExtendedReal total = 0, correction = 0;
  void add(ExtendedReal y) {
    const auto next = total + y;
    correction += std::abs(total) >= std::abs(y) ?
        (total - next) + y : (y - next) + total;
    total = next;
  }
  ExtendedReal value() const { return total + correction; }
};

// 1 - z(1 - K0/K1) lies between 1/2 and 1. Remove the common
// leading term of the asymptotic expansions before subtracting.
inline ExtendedReal radial(ExtendedReal z) {
  if (z < 1e-16) return 1;
  if (z > 1e16) return 0.5;
  const double v = static_cast<double>(z);
  if (v >= 32) {
    const double a = special::bessel_k01_asymptotic(0, 1/v);
    const double b = special::bessel_k01_asymptotic(1, 1/v);
    return 1 - z * ((b-a)/(1+b));
  }
  return 1 - z * (1 - special::bessel_k01_scaled(0,v) /
                       special::bessel_k01_scaled(1,v));
}

// Positive to the left of the unique root, negative to its right.
// Analytic endpoint signs allow open or singular endpoints.
template<class Score>
inline ExtendedReal root(Score f, ExtendedReal lo, ExtendedReal hi,
                         ExtendedReal scale, double tol, int cap, int& it) {
  if (!(lo < hi && std::isfinite(lo) && std::isfinite(hi))) return NAN;
  const double target = std::clamp(tol/32, 4e-15, 1e-13);
  const auto left = lo, right = hi;
  while (it < cap) {
    const auto v = lo/2 + hi/2;
    const auto unit = std::max(scale, std::abs(v));
    if (hi-lo <= target*unit) {
      const auto h = 0.25*std::max(1e-13,tol)*unit;
      if ((v-h > left && !(f(v-h) > 0)) ||
          (v+h < right && !(f(v+h) < 0))) return NAN;
      return v;
    }
    if (!(lo < v && v < hi)) return NAN;
    ++it;
    const auto y = f(v);
    if (!std::isfinite(y)) return NAN;
    if (y > 0) lo = v;
    else hi = v;
  }
  return NAN;
}

inline ExtendedReal location(span x, ExtendedReal a, ExtendedReal b, ExtendedReal d,
                             double tol, int cap, int& it, ExtendedReal pivot = 0) {
  const auto s = std::sqrt(((a-std::abs(b))/a)*(1+std::abs(b)/a));
  const auto shift = d*(b/a)/s;
  const auto range = std::minmax_element(x.begin(), x.end());
  const auto lo = (*range.first-pivot)-shift, hi = (*range.second-pivot)-shift;
  if (lo == hi) return lo;
  const auto score = [&](ExtendedReal m) {
    // In a nearly Laplace median gap, separate the integer signs
    // before summing the small deviations from +/-1.
    Sum body, tails;
    ExtendedReal balance = 0;
    for (double xi : x) {
      const auto y = (xi-pivot)-m, r = std::hypot(d,y);
      if (std::abs(y) <= d) body.add(y/r);
      else {
        const auto sign = std::copysign(1.,y);
        balance += sign;
        tails.add(-sign*(d/r)*(d/r)/(1+std::abs(y)/r));
      }
    }
    const ExtendedReal n = x.size(), nb = n*b;
    body.add((libm::fma(balance,a,-nb) - libm::fma(n,b,-nb))/a);
    body.add(tails.value());
    return body.value();
  };
  return root(score,lo,hi,std::min(d,hi-lo),tol,cap,it);
}

struct Moments {
  ExtendedReal y, radius, gap, excess;
};

// The Jensen gap between the mean radius and the radius at the
// mean is the average remainder above the tangent. Evaluate that
// remainder as cross^2 / (r + dot) to retain even near-tied data.
inline Moments moments(span x, ExtendedReal m, ExtendedReal d,
                       ExtendedReal origin = 0) {
  const ExtendedReal n = x.size(), pivot = x[0];
  Sum shifts, offsets;
  for (double xi : x) {
    shifts.add(xi - pivot);
    offsets.add((xi-origin)-m);
  }
  const auto center = shifts.value()/n, y = offsets.value()/n;
  const auto r0 = std::hypot(d,y);
  Sum gap, excess;
  for (double xi : x) {
    const auto u = (xi-origin)-m, r = std::hypot(d,u);
    const auto dot = (d/r0)*d + (y/r0)*u;
    const auto cross = (d/r0)*((xi-pivot)-center);
    gap.add(dot < 0 ? r-dot : cross*(cross/r)/(1+dot/r));
    excess.add(u*(u/r)/(1+d/r));
  }
  const auto g = gap.value()/n;
  return {y,r0+g,g,excess.value()/n};
}

// Joint shape equations reduce to rho = E[y]/(E[R]+1/a)
// and one root in w = a * gap, always in (0,1).
inline ExtendedReal both_shapes(const Moments& v, ExtendedReal d,
                                double tol, int cap, int& it) {
  if (!(v.gap > 0)) return NAN;
  const auto r0 = std::hypot(d,v.y);
  const auto score = [&](ExtendedReal w) {
    const auto u = v.gap/w, h = v.radius+u, rho = v.y/h;
    const auto h_gap = v.gap+u+d*(d/r0)/(1+std::abs(v.y)/r0);
    const auto s = std::sqrt((h_gap/h)*(1+std::abs(rho)));
    const auto cross = rho*(v.gap+u)*(1+r0/h)/(s+d/h);
    const auto loss = cross*(cross/r0)/(1+(rho*v.y+d*s)/r0);
    return radial(d*s/u) - w - loss/u;
  };
  return root(score,0,1,0,tol,cap,it)/v.gap;
}

inline ExtendedReal alpha_only(const Moments& v, ExtendedReal b, ExtendedReal d,
                               double tol, int cap, int& it) {
  // Bound u = 1/a using k >= 1/2 and 1/s - 1 >= rho^2/2.
  auto upper = 2*v.excess;
  if (b != 0) upper = std::min(upper, std::min(ExtendedReal(1),
      std::sqrt(2*v.excess/d))/std::abs(b));
  const auto score = [&](ExtendedReal u) {
    const auto rho = std::abs(b)*u;
    if (rho >= 1) return ExtendedReal(-1);
    const auto s = std::sqrt((1-rho)*(1+rho));
    return v.excess - d*rho*rho/(s*(1+s)) - u*(radial(d*s/u)+rho*rho)/(s*s);
  };
  return 1/root(score,0,upper,0,tol,cap,it);
}

inline ExtendedReal beta_only(const Moments& v, ExtendedReal a, ExtendedReal d,
                              double tol, int cap, int& it) {
  if (v.y == 0) return 0;
  const auto upper = std::min(ExtendedReal(1),std::abs(v.y)/(d+1.5/a));
  const auto score = [&](ExtendedReal rho) {
    const auto s = std::sqrt((1-rho)*(1+rho));
    return std::abs(v.y) - (rho/s)*(d+(1+radial(a*d*s))/(a*s));
  };
  const auto rho = root(score,0,upper,0,tol,cap,it);
  return std::copysign(a*rho,v.y);
}

} }  // namespace cppunivariate::hyperbolic_fit_detail
