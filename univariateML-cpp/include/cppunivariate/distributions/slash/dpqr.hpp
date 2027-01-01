#pragma once
#include "../../core/libm.hpp"
#include "../../special/special.hpp"
#include <cmath>
#include <algorithm>
namespace cppunivariate {
namespace distributions {
// Preserve a standardized distance above binary64 range for the power tail.
inline double slash_log_distance_cached(double x, double mu, double log_sigma) {
  const double distance=std::abs(x-mu);
  const double ld=std::isfinite(distance) || !std::isfinite(x) ? std::log(distance)
      : special::log_sum_exp(std::log(std::abs(x)),std::log(std::abs(mu)));
  return ld-log_sigma;
}
inline double slash_log_distance(double x, double mu, double sigma) {
  return slash_log_distance_cached(x,mu,std::log(sigma));
}
// Internal finite-parameter path: reuse log(sigma) across a likelihood pass.
inline double slash_log_density_cached(double x,double mu,double sigma,double log_sigma) {
  const double z=special::scaled_difference(x,mu,sigma), t=(0.5*z)*z;
  const double kernel=t<1e-8 ? -std::log(2.0)-t/2+t*t/24 : std::log(-std::expm1(-t))-2*slash_log_distance_cached(x,mu,log_sigma);
  return kernel-0.91893853320467274178-log_sigma;
}
inline double dslash(double x,double mu=0,double sigma=1,bool log=false) {
  if (!std::isfinite(mu)||!std::isfinite(sigma)||sigma<=0||std::isnan(x)) return special::kNaN;
  const double ld=slash_log_density_cached(x,mu,sigma,std::log(sigma));
  return log ? ld : std::exp(ld);
}
// Standardized upper tail S(w)=Q(w)+w*f(w) for w>=0, f the standard density.
// From 8.5 on, S(w)*w*sqrt(2*pi) is 1 within 3e-18.
inline double slash_upper(double w) {
  constexpr double c=0.39894228040143267794;
  if (w>=8.5) return c/w;
  return w==0 ? 0.5 : special::normal_upper(w)-c*std::expm1(-(0.5*w)*w)/w;
}
// S(0)-S(w), without cancellation near the median. The terms alternate and
// t=w^2/2 is below 1.2 wherever the quantile uses it.
inline double slash_central(double w) {
  const double t=(0.5*w)*w;
  double term=0.5, sum=0;
  for (int k=1;k<40;++k) {
    term*=-t/(k+1);
    const double add=term/(2*k+1);
    sum+=add;
    if (std::abs(add)<1e-18) break;
  }
  return 0.39894228040143267794*w*(0.5+sum);
}
inline double pslash(double q,double mu=0,double sigma=1,bool lower_tail=true,bool log_p=false) {
  if (!std::isfinite(mu)||!std::isfinite(sigma)||sigma<=0||std::isnan(q)) return special::kNaN;
  const double z=special::scaled_difference(q,mu,sigma), small=slash_upper(std::abs(z));
  // A subnormal c/w is still correctly rounded; only its logarithm is not.
  if (std::isnormal(small) || (small>0 && !(log_p && (z<=0)==lower_tail)))
    return special::small_tail_probability(small,z<=0,lower_tail,log_p);
  const double lp=-0.91893853320467274178-slash_log_distance(q,mu,sigma);
  return special::tail_probability(special::tails_from_log(lp,z<=0),lower_tail,log_p);
}
inline double qslash(double p,double mu=0,double sigma=1,bool lower_tail=true,bool log_p=false) {
  if(!(std::isfinite(mu)&&std::isfinite(sigma)&&sigma>0)||std::isnan(p)||(log_p?p>0:p<0||p>1))return special::kNaN;
  constexpr double c=0.39894228040143267794;
  const double offset=special::probability_offset(p,log_p)*(lower_tail?1.0:-1.0), distance=std::abs(offset);
  if (distance<1e-4) { const double y=offset*5.0132565492620010048,y2=y*y; return libm::fma(sigma,y*(1+y2/12+y2*y2/80),mu); }
  const bool left=offset<0;
  const double sign=left?-1.0:1.0;
  const double small=special::smaller_probability(p,left,lower_tail,log_p);
  if (small<=c/8.5) {
    // The tail is c/w. Spread the factors when 1/small leaves the normal range.
    if (std::isnormal(small)) return libm::fma(sign*sigma,c/small,mu);
    if (log_p && left==lower_tail) {
      if (p==special::kNegInf) return sign*special::kPosInf;
      const double root=std::exp(-0.25*p);
      return libm::fma(sign*root,((root*sigma)*root)*(c*root),mu);
    }
    if (small==0) return sign*special::kPosInf;
    return libm::fma(sign*(c/std::scalbn(small,100)),std::scalbn(sigma,100),mu);
  }
  // Halley steps on the density scale: cubic, so a step below 1e-6 is the last.
  double w=distance*5.0132565492620010048;
  for (int k=0;k<50;++k) {
    const double t=(0.5*w)*w, e=std::expm1(-t), f=-c*e/w/w;
    const double r=distance<=0.25 ? distance-slash_central(w) : slash_upper(w)-small;
    const double df=(c*(1+e)-2*f)/w, step=r/f/std::max(0.1,1+r*df/(2*f*f));
    w=std::max(w*0.5,w+step);
    if (std::abs(step)<=1e-6*w) break;
  }
  return libm::fma(sign*sigma,w,mu);
}
template <typename Rng> inline double rslash(Rng& rng,double mu=0,double sigma=1) {if(!std::isfinite(mu)||!std::isfinite(sigma)||sigma<=0)return special::kNaN;return mu+sigma*rng.rnorm()/rng.runif(0,1);}
}
}
