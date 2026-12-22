// Binomial and negative binomial tails through the package's own beta tails.
//
// Both are incomplete betas at the success probability, with the count as a
// shape. Boost's version loses digits as the shapes grow (1e-7 relative at
// shapes of 1e13), so the counts take the routes behind pbeta instead.
#pragma once
#include "beta_tails.hpp"
#include "tails.hpp"
#include <algorithm>
#include <cmath>
namespace cppunivariate { namespace special {
// log I_x(a,b) and log(1-I_x(a,b)) for 0<x<1 and finite positive two-word
// shapes. Above 2^53 a count and count+1 are the same double, and size-count
// can lose several standard deviations. The tail depends on the shapes mainly
// through the distance (a+b)*x-a from the mean, so the low words move x to keep
// that distance. What remains is a relative change of low/high in the shapes at
// a fixed distance, which the logarithm of the tail does not resolve.
inline LogTails beta_log_tails(double x,compensated_log::Number first,compensated_log::Number second) {
  namespace md=missing_detail;
  const double a=first.high, b=second.high;
  const double shift=x*(second.low/b/(1+a/b))-(1-x)*(first.low/a/(1+b/a));
  const bool small_lower=x<=0.5;
  const auto small=small_lower ? compensated_log::sum(x,shift)
      : compensated_log::add(compensated_log::sum(1,-x),{-shift,0});
  if (small.high>=1e-305) {
    const auto t=md::beta_tail(small,small_lower,a,b);
    const double value=t.in_log ? t.log.high+t.log.low : std::log(t.natural);
    if (!std::isnan(value)) return tails_from_log(value>0 ? 0 : value,t.lower);
  }
  if (small_lower && std::log(x)+std::log1p(b)<-40) {
    const auto t=md::beta_leading_tail(compensated_log::logarithm(x),true,a,b);
    const double value=t.in_log ? t.log.high+t.log.low : std::log(t.natural);
    if (value<=0) return tails_from_log(value,t.lower);
  }
  const double lx=std::log(x)+shift/x, ly=std::log1p(-x)-shift/(1-x);
  // The continued fraction below overflows at such shapes. With b this much
  // larger than a, -b*log(1-X) is a gamma variable of shape a to a relative a/b.
  if (std::max(a,b)>1e150 && std::min(a,b)<1e-17*std::max(a,b)) {
    if (a<b) return gamma_log_tails(std::log(b)+std::log(-ly),a,-b*ly);
    const auto t=gamma_log_tails(std::log(a)+std::log(-lx),b,-a*lx);
    return {t.upper,t.lower,t.valid};
  }
  const double lower=md::beta_log(lx,ly,a,b,true);
  if (lower<=-0.6931471805599453) return tails_from_log(lower,true);
  return tails_from_log(md::beta_log(lx,ly,a,b,false),false);
}
} }
