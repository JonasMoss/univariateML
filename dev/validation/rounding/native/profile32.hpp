// Research only. See README.md for the arithmetic assumptions and error bounds.
#pragma once
#include "cppunivariate/core/span.hpp"
#include <algorithm>
#include <cfenv>
#include <cmath>
#include <limits>
#include <vector>
#if defined(__SSE__)
#include <xmmintrin.h>
#endif

#ifdef __FAST_MATH__
#error "Certificates require strict IEEE arithmetic"
#endif

namespace profile32 {
enum class Family { Weibull, Gumbel, Frechet };
enum class Status { Certified, Unresolved, Invalid, Unbounded, Proposal };
struct Result {
  Status status;
  float first = 0, second = 0;
  bool in_domain = false;
  double a = 0, da = 0, b = 0, db = 0;
};
namespace detail {
constexpr double ln2 = 0x1.62e42fefa39efp-1;

// log(1+x), x >= 0. Keep small increments separate from 1.
inline double logarithm(double x) {
  int k = 0;
  if (x > 0.4) {
    double m = std::frexp(1+x, &k);
    if (m < 0.7071067811865476) {
      m *= 2;
      --k;
    }
    x = m-1;
  }
  const double z = x/(2+x), q = z*z;
  double p = 1./21;
  for (int j=19; j>0; j-=2) p = 1./j + q*p;
  return k*ln2 + (2*z)*p;
}

// Only used for |x| <= 200. Reduction to |r| < 0.347.
inline double exponential(double x) {
  const int k = static_cast<int>(std::nearbyint(x/ln2));
  const double r = x-k*ln2;
  constexpr double coef[] = {1.,1.,1./2,1./6,1./24,1./120,1./720,1./5040,
      1./40320,1./362880,1./3628800,1./39916800,1./479001600,
      1./6227020800.,1./87178291200.};
  double p = coef[14];
  for (int j=13; j>=0; --j) p = coef[j]+r*p;
  return std::ldexp(p,k);
}

struct Moments { double sum = 0, weight = 0, first = 0; };
inline Moments moments(cppunivariate::span d, double s) {
  if (d.size() > 16) {
    const auto m = d.size()/2;
    const auto l = moments({d.data(), m},s);
    const auto r = moments({d.data()+m, d.size()-m},s);
    return {l.sum+r.sum, l.weight+r.weight, l.first+r.first};
  }
  Moments a;
  for (double z : d) {
    const double t = z/s;
    const double w = t > 64 ? 0 : exponential(-t);
    a.sum += z;
    a.weight += w;
    a.first += z*w;
  }
  return a;
}

// Only a proposal. The arithmetic here need not be certified.
inline double propose(cppunivariate::span d, double mean) {
  double lo = 0, hi = mean, s = mean, best = s, error = INFINITY;
  for (int i=0; i<24; ++i) {
    double w=0, a=0, b=0;
    for (double z : d) {
      const double e = std::exp(-z/s);
      w += e;
      a += e*z;
      b += e*z*z;
    }
    const double e = a/w, f = s-mean+e;
    if (std::abs(f) < error) {
      error = std::abs(f);
      best = s;
    }
    if (error < 1e-14*s) break;
    if (f > 0) hi = s;
    else lo = s;
    const double step = f/(1+(b/w-e*e)/(s*s));
    const double trial = s-step;
    s = lo < trial && trial < hi && std::abs(step)<0.875*(hi-lo)
        ? trial : (lo+hi)/2;
  }
  return best;
}

inline bool round_cell(double center, double radius, float& value) {
  // One step outwards covers the final binary64 endpoint operation.
  const double lo = std::nextafter(center-radius,-INFINITY);
  const double hi = std::nextafter(center+radius, INFINITY);
  constexpr double limit = std::numeric_limits<float>::max();
  if (!(lo >= -limit && hi <= limit)) return false;
  const float a = static_cast<float>(lo), b = static_cast<float>(hi);
  if (a != b || std::signbit(a) != std::signbit(b)) return false;
  value = a;
  return true;
}
}  // namespace detail

inline Result fit(cppunivariate::basic_span<float> x, Family family,
                  float threshold = 0, bool certify = true) {
  static_assert(std::numeric_limits<float>::is_iec559 && sizeof(float)==4);
  static_assert(std::numeric_limits<double>::is_iec559 && sizeof(double)==8);
#if defined(__SSE__)
  // Reject flush-to-zero, denormals-are-zero and non-nearest MXCSR modes.
  if ((_mm_getcsr() & 0xe040u) != 0) return {Status::Unresolved};
#endif
  if (family != Family::Weibull && family != Family::Gumbel && family != Family::Frechet)
    return {Status::Invalid};
  if (x.empty() || !std::isfinite(threshold) ||
      (family != Family::Frechet && threshold != 0)) return {Status::Invalid};
  if (x.size() > (1u<<24) || std::fegetround() != FE_TONEAREST)
    return {Status::Unresolved};
  double low=x[0], high=x[0];
  for (double v : x) {
    if (!std::isfinite(v)) return {Status::Invalid};
    low = std::min(low,v);
    high = std::max(high,v);
  }
  if (family != Family::Gumbel && low <= threshold) return {Status::Invalid};
  if (low == high) return {Status::Unbounded};
  const double anchor = family == Family::Weibull ? high : low-threshold;
  std::vector<double> d(x.size());
  double sum = 0;
  for (std::size_t i=0; i<x.size(); ++i) {
    const double v = x[i];
    d[i] = family == Family::Gumbel ? v-low :
           detail::logarithm(family == Family::Weibull ? (high-v)/v : (v-low)/anchor);
    sum += d[i];
  }
  const double n = static_cast<double>(x.size());
  const cppunivariate::span distances{d.data(),d.size()};
  const double s = detail::propose(distances,sum/n);
  if (!(s > 1e-110 && s < 1e40)) return {Status::Unresolved};
  if (!certify) {
    double w = 0;
    for (double z : d) w += std::exp(-z/s);
    const double l = s*std::log(n/w);
    Result r{Status::Proposal};
    r.a = family == Family::Gumbel ? anchor+l : 1/s;
    r.b = family == Family::Gumbel ? s : anchor*std::exp(family==Family::Weibull ? -l : l);
    return r;
  }

  const auto m = detail::moments(distances,s);
  const double mean = m.sum/n, e = m.first/m.weight;
  if (!(m.weight >= 1 && m.weight <= n)) return {Status::Unresolved};
  const double ds = std::abs(s-mean+e) + 4e-14*(s+mean) + 2.6e-12*e;
  if (!(ds < 0.01*s)) return {Status::Unresolved};
  const double l = s*detail::logarithm((n-m.weight)/m.weight);
  const double dl = (1+detail::logarithm(n-1))*ds + 1.8e-12*s;
  Result r{Status::Unresolved};
  if (family == Family::Gumbel) {
    r.a = anchor+l;
    r.da = dl + 1e-15*std::abs(r.a);
    r.b = s;
    r.db = ds;
  } else {
    if (!(l <= 200 && dl < 0.01)) return r;
    r.a = 1/s;
    r.da = r.a*(1.02*ds/s + 1e-15);
    r.b = anchor*detail::exponential(family==Family::Weibull ? -l : l);
    r.db = r.b*(1.02*dl + 2e-13);
  }
  if (detail::round_cell(r.a,r.da,r.first) && detail::round_cell(r.b,r.db,r.second)) {
    r.status = Status::Certified;
    r.in_domain = r.second > 0 && (family == Family::Gumbel || r.first > 0);
  }
  return r;
}
}  // namespace profile32
