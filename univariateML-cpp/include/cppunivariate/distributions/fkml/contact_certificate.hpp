#pragma once
#include "../../core/libm.hpp"
#include "scalar_certificate.hpp"

namespace cppunivariate {
namespace fkml {
namespace contact_certificate {
namespace sc = scalar_certificate;
typedef sc::Box Box;

// Orient a single contact at the left endpoint. Its location is forced
// by strict decrease, so z = distance / scale - 1 along this face.
inline FitResult check(span x, FitResult fit, double tol, int limit) {
#if defined(__FAST_MATH__)
  return fit;
#endif
  if (fit.status!=FitStatus::uncertified || (fit.a==1)==(fit.b==1) ||
      !std::numeric_limits<long double>::is_iec559 ||
      std::numeric_limits<long double>::digits<64 || std::fegetround()!=FE_TONEAREST ||
      limit-fit.evaluations<51) return fit;
  const double sign=fit.a==1 ? 1 : -1;
  const double b=fit.a==1 ? fit.b : fit.a;
  if (!(b>=0 && b<1)) return fit;
  const auto range=std::minmax_element(x.begin(),x.end());
  const double anchor=sign==1 ? *range.first : -*range.second;
  double l=.99*fit.sigma, r=1.01*fit.sigma;
  if (!(l>0 && std::isfinite(r))) return fit;
  for (int i=0;i<46;++i) {
    const double s=l+(r-l)/2;
    if (s==l || s==r) break;
    ++fit.evaluations;
    long double score=0;
    for (double y : x) {
      const long double w=(sign*static_cast<long double>(y)-anchor)/s;
      const auto inv=fkml_detail::inverse(w-1,0,1,1,b);
      const long double v=inv.left ? -std::expm1(inv.log_small) : std::exp(inv.log_small);
      if (!(v>0)) { score=INFINITY; break; }
      score+=w*(1-b)*libm::pow(v,b-2)*std::exp(2*inv.log_density)-1;
    }
    if (score>0) l=s;
    else r=s;
  }
  const double s=l+(r-l)/2;
  const double radius=.25*std::min(tol,1e-10)*std::min(1.,s);
  const double lo=s-radius, hi=s+radius;
  if (!(0<lo && lo<s && s<hi && std::isfinite(hi))) return fit;
  const auto evaluate=[&](double scale, sc::Value& out) {
    ++fit.evaluations;
    const Box log_s=sc::logarithm(scale);
    for (double y : x) {
      const Box w=(Box(sign*y)-anchor)/scale, z=w-1;
      if (!z.valid() || (b>0 && (1-b*z).lo<=0)) return false;
      Box g=0, ld=0;
      if (!sc::observation(static_cast<double>(z.hi),0,1,1,b,z,g,ld)) return false;
      out.score=out.score-(1+w*g);
      out.ll=out.ll-log_s-ld;
    }
    return out.ll.valid() && out.score.valid();
  };
  sc::Value left,right,center;
  if (!evaluate(lo,left) || left.score.lo<=0 || !evaluate(hi,right) ||
      right.score.hi>=0 || !evaluate(s,center)) return fit;
  double m=anchor+s;
  if (!std::isfinite(m)) return fit;
  if (!holds_detail::within(anchor,m,s,1)) m=std::nextafter(m,-INFINITY);
  const double mu=sign*m;
  if (!std::isfinite(mu) || !holds_detail::within(*range.first,mu,s,fit.a) ||
      !holds_detail::within(-*range.second,-mu,s,fit.b)) return fit;
  const long double distance=std::max((Box(s)-lo).hi,(Box(hi)-s).hi);
  const Box m_error=Box(m)-(Box(anchor)+Box(lo,hi));
  if (!m_error.valid() || std::max({distance,-m_error.lo,m_error.hi})>
      (Box(tol)*std::min(1.,lo)).lo) return fit;
  const Box gain=Box(std::max(-center.score.lo,center.score.hi))*distance/lo;
  long double ll=0;
  ++fit.evaluations;
  for (double y : x) ll+=distributions::dfkml(y,mu,s,fit.a,fit.b,true);
  const double reported=ll;
  const Box error=Box(center.ll.lo,(center.ll+gain).hi)-reported;
  if (!error.valid() || std::max(-error.lo,error.hi)>9e-11L) return fit;
  return {FitStatus::certified,mu,s,fit.a,fit.b,reported,fit.evaluations};
}

}  // namespace contact_certificate
}  // namespace fkml
}  // namespace cppunivariate
