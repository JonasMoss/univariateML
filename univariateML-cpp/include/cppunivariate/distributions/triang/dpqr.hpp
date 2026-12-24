#pragma once
#include "../../special/tails.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate {
namespace distributions {
inline bool triang_valid(double a,double b,double c) {
  return std::isfinite(a)&&std::isfinite(b)&&std::isfinite(c)&&a<b&&a<=c&&c<=b;
}
inline double dtriang(double x,double a,double b,double c,bool log=false) {
  if(!triang_valid(a,b,c)||std::isnan(x)) return std::numeric_limits<double>::quiet_NaN();
  // An overflowing width is quartered, as in the quantile.
  if(!std::isfinite(b-a)) {
    const double v=dtriang(x*0.25,a*0.25,b*0.25,c*0.25,true)-1.3862943611198906188;
    return log?v:std::exp(v);
  }
  double v=-INFINITY;
  if(x>=a&&x<=b) {
    v=std::log(2.0)-std::log(b-a);
    if(x<c) v+=std::log(x-a)-std::log(c-a);
    if(x>c) v+=std::log(b-x)-std::log(b-c);
  }
  return log?v:std::exp(v);
}
inline double ptriang(double q,double a,double b,double c,bool lower_tail=true,bool log_p=false) {
  if (!(triang_valid(a,b,c))) return special::kNaN;
  if (std::isnan(q)) return special::kNaN;
  if (q<=a) return special::tail_probability(special::tails_from_log(special::kNegInf,true),lower_tail,log_p);
  if (q>=b) return special::tail_probability(special::tails_from_log(special::kNegInf,false),lower_tail,log_p);
  if(!std::isfinite(b-a)) return ptriang(q*0.25,a*0.25,b*0.25,c*0.25,lower_tail,log_p);
  const double lw=std::log(b-a);
  double ll,lu;
  if (q<=c) {
    ll=2*std::log(q-a)-lw-std::log(c-a);
    lu=special::log_sum_exp(std::log(c-q)-lw+std::log1p((q-a)/(c-a)),std::log(b-c)-lw);
  } else {
    lu=2*std::log(b-q)-lw-std::log(b-c);
    ll=special::log_sum_exp(std::log(q-c)-lw+std::log1p((b-q)/(b-c)),std::log(c-a)-lw);
  }
  return special::tail_probability(ll<lu ? special::tails_from_log(ll,true) : special::tails_from_log(lu,false),lower_tail,log_p);
}
inline double qtriang(double p,double a,double b,double c,bool lower_tail=true,bool log_p=false) {
  if (!(triang_valid(a,b,c))) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  if (t.lower==special::kNegInf) return a;
  if (t.upper==special::kNegInf) return b;
  // An overflowing width is quartered; the omitted bits are far below it.
  if(!std::isfinite(b-a)) return 4*qtriang(p,a*0.25,b*0.25,c*0.25,lower_tail,log_p);
  // Two-word widths and roots; the square roots are taken factor by factor so
  // that no product leaves the range. root(tail) keeps half a log input.
  namespace tw=special::two_word;
  const bool small_lower=t.lower<t.upper;
  const auto width=tw::sum(b,-a), left=tw::sum(c,-a), right=tw::sum(b,-c);
  const auto root_tail=[&](bool lower) {
    return lower==lower_tail && log_p ? tw::exp({p*0.5,0})
        : tw::root(tw::probability(p,lower!=lower_tail,log_p));
  };
  // Distance from the endpoint on the side of the smaller tail.
  const auto near=small_lower?left:right, far=small_lower?right:left;
  const double log_tail=small_lower?t.lower:t.upper;
  tw::Number distance;
  if (near.high>0 && log_tail<=std::log(near.high)-std::log(width.high)) {
    distance=tw::multiply(tw::multiply(root_tail(small_lower),tw::root(width)),tw::root(near));
  } else {
    // Rationalized: width*(1-sqrt(1-u)) with u=(near+tail*far)/width.
    const auto tail=log_tail< -600
        ? tw::exp(tw::add(tw::log_probability(p,small_lower!=lower_tail,log_p),tw::log(far)))
        : tw::multiply(tw::probability(p,small_lower!=lower_tail,log_p),far);
    const auto root=tw::multiply(root_tail(!small_lower),tw::root(tw::divide(far,width)));
    distance=tw::divide(tw::add(near,tail),tw::add({1,0},root));
  }
  return small_lower ? tw::affine(a,1,distance) : tw::affine(b,1,tw::negative(distance));
}
// Preserve the original inverse transform for seeded sampler draws.
inline double triang_sampling_quantile(double p,double a,double b,double c,bool lower_tail=true,bool log_p=false) {
  if(log_p) p=std::exp(p);
  if(!triang_valid(a,b,c)||!(p>=0&&p<=1)) return std::numeric_limits<double>::quiet_NaN();
  if(!lower_tail) p=1-p;
  const double t=(c-a)/(b-a);
  return p<=t?a+(b-a)*std::sqrt(p*t):b-(b-a)*std::sqrt((1-p)*(1-t));
}
template<class Rng> inline double rtriang(Rng& rng,double a,double b,double c) {
  return triang_sampling_quantile(rng.runif(0,1),a,b,c);
}
} // namespace distributions
} // namespace cppunivariate
