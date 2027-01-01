#pragma once
#include "../../core/libm.hpp"
#include "../../special/tails.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
namespace cppunivariate {
namespace sgomp_detail {
inline double nan() { return std::numeric_limits<double>::quiet_NaN(); }
inline double inf() { return std::numeric_limits<double>::infinity(); }
inline bool valid(double b,double eta) { return b>0 && std::isfinite(b) && eta>=0 && std::isfinite(eta); }
inline double softplus(double x) { return std::max(x,0.0)+std::log1p(libm::exp(-std::abs(x))); }
inline double logadd(double a,double b) {
  if (a==-inf()) return b;
  if (b==-inf()) return a;
  return std::max(a,b)+std::log1p(libm::exp(-std::abs(a-b)));
}
// log(1-exp(-exp(t))), including exp(t) underflow.
inline double log_event(double t) {
  if (t < -36) return t;
  return special::log1mexp(-libm::exp(t));
}
inline double logcdf_z(double z,double logz,double eta) {
  return log_event(logz)-eta*libm::exp(-z);
}
inline double logsurv_z(double z,double logz,double eta) {
  if (eta==0) return -z;
  // Near the origin the sum below rounds to 1; use the small lower tail.
  const double lower=logcdf_z(z,logz,eta);
  if (lower < -0.6931471805599453) return special::log1mexp(lower);
  // S = v + (1-v)*(1-exp(-eta*v)); neither tail is subtracted.
  return logadd(-z,log_event(logz)+log_event(std::log(eta)-z));
}
// Two-word log tail at z=exp(m) with its slope in m.
struct LogTail { special::two_word::Number value; double slope; };
inline LogTail log_tail(double m,double eta,bool lower) {
  namespace tw=special::two_word;
  const auto z=tw::exp({m,0});
  const auto decay=tw::negative(z);
  const auto w=tw::exp(tw::add(tw::log(eta),decay));
  const double u=libm::exp(-z.high), v=-std::expm1(-z.high);
  if (lower) {
    const auto event=m < -80 ? tw::Number{m,0} : tw::log1mexp(decay);
    const double hazard=m < -36 ? 1 : z.high*u/v;
    return {tw::add(event,tw::negative(w)),hazard+z.high*w.high};
  }
  // S = exp(-z)*(1+eta*(1-exp(-z))*(1-exp(-w))/w), w=eta*exp(-z).
  const auto ratio=w.high<1e-40 ? tw::Number{1,0}
      : tw::divide(tw::negative(tw::expm1(tw::negative(w))),w);
  const auto factor=tw::add({1,0},tw::multiply(tw::multiply({eta,0},ratio),
      tw::negative(tw::expm1(decay))));
  return {tw::add(decay,tw::log(factor)),
          -z.high*libm::exp(-w.high)*((1+eta*v)/factor.high)};
}
}
namespace distributions {
inline double dsgomp(double x,double b,double eta,bool log=false) {
  if (!sgomp_detail::valid(b,eta) || std::isnan(x)) return sgomp_detail::nan();
  if (x<0 || std::isinf(x)) return log ? -sgomp_detail::inf() : 0;
  const double z=b*x;
  const double a=-std::expm1(-z);
  const double extra=eta==0 || a==0 ? 0 : sgomp_detail::softplus(std::log(eta)+std::log(a));
  const double ld=std::log(b)-z-eta*libm::exp(-z)+extra;
  return log ? ld : libm::exp(ld);
}
inline double psgomp(double q,double b,double eta,bool lower_tail=true,bool log_p=false) {
  if (!sgomp_detail::valid(b,eta) || std::isnan(q)) return sgomp_detail::nan();
  double lp;
  if (q<=0) lp=lower_tail ? -sgomp_detail::inf() : 0;
  else if (std::isinf(q)) lp=lower_tail ? 0 : -sgomp_detail::inf();
  else {
    const double z=b*q;
    const double cdf=-std::expm1(-z)*libm::exp(-eta*libm::exp(-z));
    if (std::isnormal(z) && std::isnormal(cdf) && cdf<=0.5)
      return special::small_tail_probability(cdf,true,lower_tail,log_p);
    const double lz=std::log(b)+std::log(q);
    lp=lower_tail ? sgomp_detail::logcdf_z(z,lz,eta) : sgomp_detail::logsurv_z(z,lz,eta);
  }
  return log_p ? lp : libm::exp(lp);
}
inline double qsgomp(double p,double b,double eta,bool lower_tail=true,bool log_p=false) {
  if (!sgomp_detail::valid(b,eta) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return sgomp_detail::nan();
  double lp=log_p ? p : std::log(p);
  if (lp==-sgomp_detail::inf()) return lower_tail ? 0 : sgomp_detail::inf();
  if (lp==0) return lower_tail ? sgomp_detail::inf() : 0;
  if (eta==0) return special::two_word::quotient(
      special::two_word::hazard(p,lower_tail,log_p),b).value.high;
  // Invert the smaller tail, retaining log probabilities throughout.
  const bool flipped=lp > -0.6931471805599453;
  if (flipped) { lp=log_p ? std::log(-std::expm1(lp)) : std::log1p(-p); lower_tail=!lower_tail; }
  // A bracket in log(b*x) also resolves probabilities below DBL_MIN.
  // b and a representable x can each be as small as exp(-745).
  // A fixed lower bracket avoids enormous intervals when log(p) and eta
  // are both huge but their quantile is ordinary.
  double lo=-1500,hi=std::log(std::numeric_limits<double>::max());
  const auto bisect=[&](double width) {
    for (int i=0;i<220 && hi-lo>=width;++i) {
      const double m=(lo+hi)/2,z=libm::exp(m);
      if (m==lo || m==hi) break;
      const double value=lower_tail ? sgomp_detail::logcdf_z(z,m,eta) : sgomp_detail::logsurv_z(z,m,eta);
      if ((value<lp)==lower_tail) lo=m; else hi=m;
    }
  };
  bisect(1e-7);
  // Below exp(-1499) even the smallest rate leaves x under the subnormals.
  if (hi < -1499) return 0;
  // Newton steps in log(z) on a two-word log tail.
  namespace tw=special::two_word;
  const auto target=tw::log_probability(p,flipped,log_p);
  tw::Number m{(lo+hi)/2,0};
  bool settled=false;
  for (int i=0;i<12 && !settled;++i) {
    const auto v=sgomp_detail::log_tail(m.high,eta,lower_tail);
    const double step=-tw::add(v.value,tw::negative(target)).high/v.slope;
    if (!(std::abs(step)<=1e-5)) break;
    m=tw::sum(m.high,step);
    // The log tail bends on the scale of z itself, so its size enters here.
    settled=std::abs(step)*(1+libm::exp(m.high))<1e-9;
    if (!settled) m.low=0;
  }
  if (!settled) {
    bisect(0);
    m={(lo+hi)/2,0};
  }
  return tw::quotient({tw::exp(m),m},b).value.high;
}
template <typename Rng>
inline double rsgomp(Rng &rng,double b,double eta) {
  if (!sgomp_detail::valid(b,eta)) return sgomp_detail::nan();
  const double e=-std::log(rng.runif(0,1));
  if (eta==0) return e/b;
  const double g=std::log(eta)-std::log(-std::log(rng.runif(0,1)));
  return std::max(e,g)/b;
}
}
}
