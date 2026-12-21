// Research verifier. Arithmetic assumptions and bounds are in binary64.md.
#pragma once
#include "profile32.hpp"

namespace profile64::detail {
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
}  // namespace profile64::detail

#include "tables64.hpp"

namespace profile64 {
struct Result {
  profile32::Status status;
  detail::DD first{}, second{};
  double first_radius = 0, second_radius = 0;
};

namespace detail {
// For |z| <= .002, use 2 atanh(z) through degree nine.
inline DD log_series(DD z) {
  const DD q = z*z;
  const double tail = 1./5+q.hi*(1./7+q.hi/9);
  constexpr DD third{0x1.5555555555555p-2,0x1.5555555555555p-56};
  return (2*z)*(1+q*(third+q*tail));
}

// log(1+gap/base). Form the gap before subtracting a held threshold.
inline DD log_increment(DD gap, DD base) {
  if (gap.hi <= 0.003*base.hi) return log_series(gap/(2*base+gap));
  const DD ratio = 1+gap/base;
  const int k = std::ilogb(ratio.hi);
  const DD m = scale(ratio,-k);
  const int j = static_cast<int>(std::nearbyint(128*m.hi));
  const double c = j/128.;
  return (k*ln2+log_grid[j-128])+log_series((m-c)/(m+c));
}

// exp(x) with |x| <= 300. Reduce to |r| < .00271.
inline DD exponential(DD x) {
  const int k = static_cast<int>(std::nearbyint(x.hi*(128/ln2.hi)));
  const int j = (k%128+128)%128;
  const DD r = x-(k/128.)*ln2;
  const double tail = 1./24+r.hi*(1./120+r.hi*(1./720+r.hi*(1./5040+r.hi/40320)));
  constexpr DD sixth{0x1.5555555555555p-3,0x1.5555555555555p-57};
  const DD p = 1+r*(1+r*(0.5+r*(sixth+r*tail)));
  return scale(exp_grid[j]*p,(k-j)/128);
}

struct Sums { DD t, w, wt, wt2; };

inline Sums moments(cppunivariate::basic_span<DD> d, DD inverse) {
  if (d.size()>16) {
    const auto n = d.size()/2;
    const auto a = moments({d.data(),n},inverse);
    const auto b = moments({d.data()+n,d.size()-n},inverse);
    return {a.t+b.t,a.w+b.w,a.wt+b.wt,a.wt2+b.wt2};
  }
  Sums m;
  for (DD v : d) {
    const DD t = v*inverse, w = exponential(-t), wt = w*t;
    m.t = m.t+t;
    m.w = m.w+w;
    m.wt = m.wt+wt;
    m.wt2 = m.wt2+wt*t;
  }
  return m;
}

// The exact residual from center.hi is center.lo plus an unknown error.
// Stay strictly inside both half-gaps, including at powers of two.
inline bool inside(DD center, double radius) {
  const double v = center.hi;
  if (!(std::abs(v) >= 0x1p-800 && std::abs(v) <= 0x1p800)) return false;
  const double down = (v-std::nextafter(v,-INFINITY))*0.5;
  const double up = (std::nextafter(v,INFINITY)-v)*0.5;
  return center.lo-radius > -down && center.lo+radius < up;
}

inline bool supported(double v) {
  return v == 0 || (std::abs(v) >= 0x1p-200 && std::abs(v) <= 0x1p200);
}
}  // namespace detail

}  // namespace profile64

#if defined(__AVX512F__) && (defined(__GNUC__) || defined(__clang__)) && !defined(PROFILE64_SCALAR)
#define PROFILE64_LANES
#include "lanes64.hpp"
#endif

namespace profile64 {
// The explicit scalar specialization is retained for paired comparisons.
template<bool EnableLanes>
inline Result fit_impl(cppunivariate::span x, profile32::Family family,
                       double mu, bool certify) {
  constexpr auto unresolved = profile32::Status::Unresolved;
  constexpr auto invalid = profile32::Status::Invalid;
  const bool gumbel = family == profile32::Family::Gumbel;
  const bool weibull = family == profile32::Family::Weibull;
  const bool frechet = family == profile32::Family::Frechet;
#if defined(__SSE__)
  if ((_mm_getcsr() & 0xe040u) != 0) return {unresolved};
#endif
  if (x.empty() || !std::isfinite(mu) || (!frechet && mu!=0) ||
      !(gumbel || weibull || frechet)) return {invalid};
  if (std::fegetround()!=FE_TONEAREST || x.size()>(1u<<24)) return {unresolved};
  double low=x[0], high=x[0];
  bool safe = detail::supported(mu);
  for (double v : x) {
    if (!std::isfinite(v)) return {invalid};
    low = std::min(low,v);
    high = std::max(high,v);
    safe = safe && detail::supported(v);
  }
  if (!gumbel && low<=mu) return {invalid};
  if (low==high) return {profile32::Status::Unbounded};
  if (!safe) return {unresolved};

  const detail::DD anchor = weibull ? detail::DD(high) : detail::two_sum(low,-mu);
  const double n = static_cast<double>(x.size());
  std::vector<double> approx(x.size());
#ifdef PROFILE64_LANES
  const bool wide = EnableLanes && certify && x.size() >= 8;
  std::vector<double> correction_parts(wide ? x.size() : 0);
  if (wide) detail::lanes::transform(x,low,high,anchor,family,approx,correction_parts);
#else
  constexpr bool wide = false;
#endif
  std::vector<detail::DD> d(certify && !wide ? x.size() : 0);
  double total=0, width=0;
  for (std::size_t i=0; i<x.size(); ++i) {
    if (wide) {
      total += approx[i];
      width = std::max(width,approx[i]);
      continue;
    }
    const double v = x[i];
    const auto gap = weibull ? detail::two_sum(high,-v) : detail::two_sum(v,-low);
    const auto base = weibull ? detail::DD(v) : anchor;
    if (certify) {
      d[i] = gumbel ? gap : detail::log_increment(gap,base);
      approx[i] = d[i].hi;
    } else {
      approx[i] = gumbel ? gap.hi : std::log1p(gap.hi/base.hi);
    }
    total += approx[i];
    width = std::max(width,approx[i]);
  }
  const double s = profile32::detail::propose({approx.data(),x.size()},total/n);
  if (!(s >= 0x1p-120 && s <= 0x1p220 && width <= 255*s)) return {unresolved};
  if (!certify) {
    double w=0;
    for (double z : approx) w += std::exp(-z/s);
    const double l = s*std::log(n/w);
    return {profile32::Status::Proposal, gumbel ? anchor.hi+l : 1/s,
            gumbel ? s : anchor.hi*std::exp(weibull ? -l : l)};
  }

  // Use dimensionless scale u = true scale / s, evaluated at u = 1.
  const auto inverse = detail::DD(1)/s;
  const auto m =
#ifdef PROFILE64_LANES
      wide ? detail::lanes::reduce({approx.data(),x.size()},{correction_parts.data(),x.size()},inverse) :
#endif
      detail::moments({d.data(),d.size()},inverse);
  const auto e = m.wt/m.w;
  const auto f = (1-m.t/n)+e;
  const auto slope = 1+(m.wt2/m.w-e*e);
  if (!(slope.hi >= 0.99 && m.w.hi >= 1 && m.w.hi <= n)) return {unresolved};
  const double radius = 1.001*std::abs(f.hi)+1e-23;
  if (!(radius < 1e-8)) return {unresolved};
  const auto correction = -f/slope;
  const auto logmean = detail::log_increment(detail::DD(n)-m.w,m.w);
  const auto scale = s*(1+correction);
  const auto location = s*(logmean+(logmean-e)*correction);
  const double t = 1+width/s;
  const double du = 2*t*t*t*radius*radius+1e-23;
  const double dl = s*(18*du+t*t*radius*radius+1e-23);

  Result out{unresolved};
  if (gumbel) {
    out.first = anchor+location;
    out.first_radius = dl + 1e-26*std::abs(anchor.hi);
    out.second = scale;
    out.second_radius = s*du;
  } else {
    if (!(std::abs(location.hi)<299 && dl<0.01 && du<0.01)) return out;
    out.first = 1/scale;
    out.first_radius = 1.1*du*out.first.hi;
    out.second = anchor*detail::exponential(weibull ? -location : location);
    out.second_radius = (1.1*dl+1e-25)*out.second.hi;
  }
  if (detail::inside(out.first,out.first_radius) && detail::inside(out.second,out.second_radius))
    out.status = profile32::Status::Certified;
  return out;
}

inline Result fit(cppunivariate::span x, profile32::Family family,
                  double mu = 0, bool certify = true) {
  return fit_impl<true>(x,family,mu,certify);
}
}  // namespace profile64
