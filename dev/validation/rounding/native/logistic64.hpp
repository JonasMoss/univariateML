// Research only. See ../logistic.md and ../llogistic.md for the score and arithmetic bounds.
#pragma once
#include "profile64.hpp"

namespace logistic64 {
namespace detail {
typedef profile64::detail::DD DD;

struct Proposal { double a, scale; };

// Ordinary damped Newton in location/scale and range/scale coordinates.
// No step or libm accuracy assumption is needed by the subsequent test.
inline Proposal propose(cppunivariate::span y, double width, double abs_sum) {
  const double n = static_cast<double>(y.size());
  double a = 0, b = n/abs_sum;
  for (int j=0; j<24; ++j) {
    double g=0, h=0, p=0, q=0, r=0;
    for (double v : y) {
      const double t = std::tanh((a-b*v)/2);
      const double w = (1-t*t)/2;
      g += t;
      h -= v*t;
      p += w;
      q -= v*w;
      r += v*v*w;
    }
    r += n/(b*b);
    h -= n/b;
    const double det = p*r-q*q;
    if (!(det>0)) break;
    const double da = (q*h-r*g)/det, db = (q*g-p*h)/det;
    const double step = 1/std::max({1.,std::abs(da)/2,2*std::abs(db)/b});
    a += step*da;
    b += step*db;
    if (std::max(std::abs(da),std::abs(db)/b)<2e-14) break;
  }
  return {a,width/b};
}

struct Scores { DD g, h, p, q, r; };

// Signed log(origin/value), preserving differences of adjacent floats.
inline DD log_distance(double origin, double value) {
  const double base = std::min(origin,value);
  const DD gap = certified64::two_sum(std::max(origin,value),-base);
  const DD d = profile64::detail::log_increment(gap,base);
  return value>origin ? -d : d;
}

template<bool Log, bool WideLog=false>
inline Scores scores(cppunivariate::span x, double origin, DD inv, double a) {
#ifdef PROFILE64_LANES
  constexpr std::size_t block = WideLog ? 16 : 128;
#else
  constexpr std::size_t block = 16;
#endif
  if (x.size()>block) {
    const auto n = x.size()/2;
    const auto l = scores<Log,WideLog>({x.data(),n},origin,inv,a);
    const auto r = scores<Log,WideLog>({x.data()+n,x.size()-n},origin,inv,a);
    return {l.g+r.g,l.h+r.h,l.p+r.p,l.q+r.q,l.r+r.r};
  }
#ifdef PROFILE64_LANES
  if (!WideLog && x.size()>=8) {
    namespace lanes = profile64::detail::lanes;
    typedef lanes::Pair Pair;
    Pair g(0.), h(0.), p(0.), q(0.), r(0.);
    const Pair one(1.);
    for (std::size_t i=0; i<x.size(); i+=8) {
      const __mmask8 mask = (1u<<std::min<std::size_t>(8,x.size()-i))-1;
      const auto values = _mm512_mask_loadu_pd(lanes::splat(origin),mask,x.data()+i);
      const auto o = lanes::splat(origin);
      Pair distance = lanes::sum(o,-values);
      if constexpr (Log) {
        const auto base = _mm512_min_pd(o,values);
        const auto gap = lanes::sum(_mm512_max_pd(o,values),-base);
        const auto d = lanes::logarithm(gap,Pair(base));
        const auto neg = _mm512_cmp_pd_mask(o,values,_CMP_LT_OQ);
        distance = Pair(_mm512_mask_mov_pd(d.hi,neg,-d.hi),
                        _mm512_mask_mov_pd(d.lo,neg,-d.lo));
      }
      const auto z = Pair(a)+distance*Pair(inv);
      const auto e = lanes::exponential8(z);
      const auto raw = (e-one)/(e+one);
      const Pair t(_mm512_maskz_mov_pd(mask,raw.hi),_mm512_maskz_mov_pd(mask,raw.lo));
      const Pair half(_mm512_maskz_mov_pd(mask,lanes::splat(.5)));
      const auto w = half*(one-t*t);
      g = g+t;
      h = h+z*t;
      p = p+w;
      q = q+z*w;
      r = r+(z*w)*z;
    }
    return {lanes::horizontal(g),lanes::horizontal(h),lanes::horizontal(p),
            lanes::horizontal(q),lanes::horizontal(r)};
  }
#endif
  Scores out;
  for (double v : x) {
    DD distance;
    if constexpr (WideLog)
      distance = v>origin ? -profile64::detail::log_ratio(v,origin)
                          : profile64::detail::log_ratio(origin,v);
    else
      distance = Log ? log_distance(origin,v) : certified64::two_sum(origin,-v);
    const DD z = a+distance*inv;
    const DD e = profile64::detail::exponential(z);
    const DD t = (e-1)/(e+1), w = .5*(1-t*t);
    out.g = out.g+t;
    out.h = out.h+z*t;
    out.p = out.p+w;
    out.q = out.q+z*w;
    out.r = out.r+(z*w)*z;
  }
  return out;
}

// Called only if interval rounding of location failed. All input exponents
// are guarded, so halving is exact and TwoSum keeps the exact midpoint.
inline bool symmetry(std::vector<double>& sorted, DD& center) {
  std::sort(sorted.begin(),sorted.end());
  const auto sum = certified64::two_sum(sorted.front(),sorted.back());
  for (std::size_t i=1; i<(sorted.size()+1)/2; ++i) {
    const auto other = certified64::two_sum(sorted[i],sorted[sorted.size()-1-i]);
    if (sum.hi!=other.hi || sum.lo!=other.lo) return false;
  }
  center = {sum.hi==0 ? 0. : .5*sum.hi, .5*sum.lo};
  return true;
}
}  // namespace detail

template<bool Log, bool WideLog=false>
inline profile64::Result fit_impl(cppunivariate::span x, bool certify) {
  constexpr auto unknown = profile32::Status::Unresolved;
  if (!certified64::supported_environment() || x.size()>(1u<<24)) return {unknown};
  if (x.empty()) return {profile32::Status::Invalid};
  double low=x[0], high=x[0];
  bool safe = true;
  for (double v : x) {
    if (!std::isfinite(v)) return {profile32::Status::Invalid};
    low = std::min(low,v);
    high = std::max(high,v);
    safe = safe && profile64::detail::supported(v);
  }
  if (Log && low<=0) return {profile32::Status::Invalid};
  if (low==high) return {profile32::Status::Unbounded};
  if constexpr (WideLog) {
    static_assert(Log);
    if (!certify) return {unknown};
  } else if (!safe) return {unknown};

  std::vector<double> y(x.begin(),x.end());
  const auto median = y.begin()+y.size()/2;
  std::nth_element(y.begin(),median,y.end());
  const double origin = *median;
  const double width = WideLog ? profile64::detail::log_ratio(high,low).hi :
                       Log ? detail::log_distance(high,low).hi : high-low;
  double abs_sum = 0;
  for (double& v : y) {
    if constexpr (Log) {
      const double d = WideLog ?
          profile64::detail::log_ratio(std::max(v,origin),std::min(v,origin)).hi :
          std::log1p(std::abs(v-origin)/std::min(v,origin));
      v = (v<origin ? -d : d)/width;
    } else {
      v = (v-origin)/width;
    }
    abs_sum += std::abs(v);
  }
  const auto proposal = detail::propose({y.data(),y.size()},width,abs_sum);
  const double a=proposal.a, s=proposal.scale;
  if (Log && !certify) return {profile32::Status::Proposal,1/s,origin*std::exp(s*a)};
  if (!certify) return {profile32::Status::Proposal,origin+s*a,s};
  if (!(s>=0x1p-260 && s<=0x1p210 && std::abs(a)<=128 && width<=128*s))
    return {unknown};

  // Coordinates (A,B) with standardized residual A+B*z, evaluated at (0,1).
  typedef profile64::detail::DD DD;
  const auto m = detail::scores<Log,WideLog>(x,origin,DD(1)/s,a);
  const double n = static_cast<double>(x.size());
  const DD g=m.g/n, h=m.h/n-1, p=m.p/n, q=m.q/n, r=m.r/n+1;
  const double det = p.hi*r.hi-q.hi*q.hi;
  if (!(det>0)) return {unknown};
  const double u=r.hi/det, v=-q.hi/det, w=p.hi/det;
  const double norm = 1.01*(std::max(std::abs(u),std::abs(w))+std::abs(v));
  if (!(norm<=64)) return {unknown};
  const DD da=-(u*g+v*h), db=-(v*g+w*h);
  // The smaller predictor bound limits score amplification when a large
  // log-axis scale would otherwise dominate the public scale radius.
  const bool small = WideLog && std::abs(a)+width/s<=8;
  const double noise = (1+norm)*(small ? 1e-23 : Log ? 1e-21 : 1e-22);
  const double radius = 2.1*(std::max(std::abs(da.hi),std::abs(db.hi))+noise);
  if (!(radius<1e-8)) return {unknown};
  const double row1 = std::abs((1-u*p-v*q).hi)+std::abs((u*q+v*r).hi);
  const double row2 = std::abs((v*p+w*q).hi)+std::abs((1-v*q-w*r).hi);
  const double z = 1.01*(1+std::abs(a)+width/s);
  const double contraction = 1.01*std::max(row1,row2)+1e-15+
                             norm*(z*z*z/4+4)*radius;
  if (!(contraction<0.25)) return {unknown};
  const double error = 1.1*(noise+contraction*radius);
  profile64::Result out{unknown};
  if constexpr (Log) {
    const DD offset = s*(a+da/(1+db));
    if (!(std::abs(offset.hi)<(WideLog ? 1500 : 290) && s<=(WideLog ? 1500 : 300))) return out;
    out.first = (1+db)/s;
    if constexpr (WideLog)
      out.second = profile64::detail::shifted_exp(origin,offset,out.second_shift);
    else
      out.second = origin*profile64::detail::exponential(offset);
    out.first_radius = 1.1*error/s;
    out.second_radius = out.second.hi*(1.2*s*error+1e-25);
    if (x.size()==2 && low>=0x1p-200 && high<=0x1p200 &&
        std::nextafter(low,high)==high) {
      // Reflection gives G=sqrt(low*high). For half-gap h, midpoint M,
      // M-G=h²/(M+G) lies between h*2^-55 and h*2^-54. Center on the
      // predecessor of h relative to low and retain a strict upper cut.
      const double h = (high-low)/2;
      out.second = {low,std::nextafter(h,0.)};
      out.second_radius = h*0x1.cp-54;
    }
    if (certified64::inside(out.first,out.first_radius) &&
        certified64::inside(out.second,out.second_radius))
      out.status = profile32::Status::Certified;
    return out;
  }
  out.first = origin+s*(a+da/(1+db));
  out.second = s/(1+db);
  out.first_radius = 1.1*s*error + 1e-26*std::abs(origin);
  out.second_radius = 1.1*s*error;
  if (!certified64::inside(out.second,out.second_radius)) return out;
  if (!certified64::inside(out.first,out.first_radius)) {
    y.assign(x.begin(),x.end());
    if (!detail::symmetry(y,out.first)) return out;
    out.first_radius = 0;
    if (!certified64::inside(out.first,0)) return out;
  }
  out.status = profile32::Status::Certified;
  return out;
}

inline profile64::Result fit(cppunivariate::span x) {
  return fit_impl<false>(x,true);
}

inline profile64::Result fit_llogis(cppunivariate::span x) {
  return fit_impl<true>(x,true);
}
}  // namespace logistic64
