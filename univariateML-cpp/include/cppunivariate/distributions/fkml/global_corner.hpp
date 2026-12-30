#pragma once
#include "scalar_certificate.hpp"

// Sufficient full-square result. See dev/research/fkml/global_corner.md.
namespace cppunivariate::fkml::global_corner {
namespace sc = scalar_certificate;
typedef sc::Box Box;

// Precondition: sorted finite observations in the proposed orientation.
inline bool separated(const std::vector<double>& y) {
  const auto k=y.size()/2;
  if (k<10 || y.size()!=2*k+1 || y[k]<=y[0]) return false;
  const auto unit=global_uniform::distance(y[0],y[k]);
  if (fixed_uint::compare(global_uniform::times(global_uniform::distance(y[0],y[k-1]),512),unit)>0) return false;
  global_uniform::UInt total;
  auto required=global_uniform::times(unit,128);
  for (std::size_t i=0;i<k;++i) {
    global_uniform::accumulate(total,global_uniform::distance(y[0],y[i]));
    if (fixed_uint::compare(required,global_uniform::distance(y[0],y[k+1+i]))>0) return false;
    // The preceding test bounds required by a binary64 span before doubling.
    required=global_uniform::times(required,2);
  }
  return fixed_uint::compare(global_uniform::times(total,32),unit)<=0;
}

// For a distance z in scale units the survival probability v solves
// v*(z+v)=1. Only the two checked inequalities certify the enclosure.
inline Box survival(Box z) {
  if (!z.valid() || z.hi<0) return NAN;
  z.lo=std::max(z.lo,0.L);
  const auto guess=[](long double t) {return 2/(t+std::hypot(t,2.L));};
  const Box v(guess(z.hi)*(1-1e-17L),guess(z.lo)*(1+1e-17L));
  if (!v.valid() || v.lo<=0 || !((Box(v.lo)*(z+v.lo)).hi<1 &&
                                 (Box(v.hi)*(z+v.hi)).lo>1)) return NAN;
  return v;
}

inline bool evaluate(const std::vector<double>& y, Box origin, Box scale, sc::Value& out) {
  const Box ls(sc::logarithm(scale.lo).lo,sc::logarithm(scale.hi).hi);
  for (double x : y) {
    const Box v=survival((Box(x)-origin)/scale);
    if (!v.valid()) return false;
    const Box w=v*v, denom=1+w;
    out.score=out.score+2*(1-w)/(denom*denom)-1;
    const Box density=w/denom;
    out.ll=out.ll+Box(sc::logarithm(density.lo).lo,sc::logarithm(density.hi).hi)-ls;
  }
  return out.score.valid() && out.ll.valid();
}

inline std::optional<FitResult> check(span x, const Holds& h, double tol, int limit) {
#if defined(__FAST_MATH__)
  return {};
#endif
  if (x.size()<21 || x.size()%2==0 || h.mu || h.sigma ||
      limit<59 || !std::numeric_limits<long double>::is_iec559 ||
      std::numeric_limits<long double>::digits<64 || std::fegetround()!=FE_TONEAREST)
    return {};
  std::vector<double> y(x.begin(),x.end());
  std::sort(y.begin(),y.end());
  int sign=1;
  if (!separated(y)) {
    sign=-1;
    std::reverse(y.begin(),y.end());
    for (double& t : y) t=-t;
    if (!separated(y)) return {};
  }
  if ((h.a && *h.a!=sign) || (h.b && *h.b!=-sign)) return {};
  const double anchor=y.front();
  const long double unit=static_cast<long double>(y[y.size()/2])-anchor;
  long double l=unit/8, r=2*unit;
  int used=0;
  for (int j=0;j<55;++j) {
    const auto s=(l+r)/2;
    long double score=0;
    ++used;
    for (double t : y) {
      const long double z=(static_cast<long double>(t)-anchor)/s;
      const long double v=2/(z+std::hypot(z,2.L)), w=v*v;
      score+=2*(1-w)/((1+w)*(1+w))-1;
    }
    if (score>0) l=s;
    else r=s;
  }
  const double s=(l+r)/2;
  if (!(s>0 && std::isfinite(s))) return FitResult{FitStatus::failed,NAN,NAN,NAN,NAN,NAN,used};
  const long double radius=std::min(1e-14L*s, .25L*tol*std::min(1.,s));
  const Box range(s-radius,s+radius);
  double m=anchor+s;
  if (!std::isfinite(m)) return FitResult{FitStatus::failed,NAN,NAN,NAN,NAN,NAN,used};
  if (!holds_detail::within(anchor,m,s,1)) m=std::nextafter(m,-INFINITY);
  if (!holds_detail::within(anchor,m,s,1)) return FitResult{FitStatus::failed,NAN,NAN,NAN,NAN,NAN,used};
  const Box error=Box(m)-(Box(anchor)+range);
  const Box bound=Box(tol)*std::min(1.L,range.lo);
  sc::Value lo,hi,opt,actual;
  used+=4;
  if (!range.valid() || !error.valid() || !(range.lo>0 && range.lo<s && s<range.hi) ||
      !(std::max({-error.lo,error.hi,(Box(s)-range.lo).hi,(Box(range.hi)-s).hi})<=bound.lo) ||
      !evaluate(y,anchor,range.lo,lo) || lo.score.lo<=0 ||
      !evaluate(y,anchor,range.hi,hi) || hi.score.hi>=0 ||
      !evaluate(y,anchor,range,opt) || !evaluate(y,Box(m)-s,s,actual))
    return FitResult{FitStatus::failed,NAN,NAN,NAN,NAN,NAN,used};
  const double ll=(actual.ll.lo+actual.ll.hi)/2;
  const Box diff=Box(std::min(actual.ll.lo,opt.ll.lo),std::max(actual.ll.hi,opt.ll.hi))-ll;
  if (!diff.valid() || std::max(-diff.lo,diff.hi)>9e-11L)
    return FitResult{FitStatus::failed,NAN,NAN,NAN,NAN,NAN,used};
  return FitResult{FitStatus::certified,sign*m,s,double(sign),double(-sign),ll,used};
}
}  // namespace cppunivariate::fkml::global_corner
