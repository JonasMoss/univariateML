#pragma once
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate { namespace distributions {
// Keep the ordinary lattice arithmetic, with the part of the offset that x+offset
// loses above 2^53 added last. Halve only an overflowing finite difference: the
// half-difference fits even for opposite binary64 endpoints.
inline double dnorm_standardize(double x, double offset, double mean, double sd) {
  const double edge = x + offset;
  const double delta = (edge - mean) + (std::isfinite(edge) ? special::addition_residual(x, offset, edge) : 0);
  if (std::isfinite(delta) || !std::isfinite(x)) return delta / sd;
  return ((x * 0.5 - mean * 0.5) / sd) * 2;
}
// Log probability of a standard normal interval. Subtract on the small-tail side.
inline double dnorm_interval(double a, double b) {
  if (!(a < b)) return -std::numeric_limits<double>::infinity();
  const double mid = a + (b-a)/2, w = b-a;
  if (w*(1+std::abs(mid)) < 1e-5)
    return -0.5*mid*mid - 0.91893853320467274178 + std::log(w)
           + std::log1p(((mid*w)*(mid*w)-w*w)/24);
  const bool lower = a+b < 0;
  const double hi = special::fs_normal_p(lower ? b : a, lower, true);
  const double lo = special::fs_normal_p(lower ? a : b, lower, true);
  return hi == -INFINITY ? hi : hi + special::fs_log1mexp(lo-hi);
}
inline double ddnorm(double x, double mean, double sd, bool log = false) {
  if (!std::isfinite(mean) || !std::isfinite(sd) || sd <= 0 || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  double lp = -std::numeric_limits<double>::infinity();
  if (std::isfinite(x) && x == std::floor(x)) {
    const double mid=dnorm_standardize(x,0.5,mean,sd), w=1/sd;
    if (!std::isfinite(mid) || (w>1e16 && std::abs(mid)<=w)) {
      // A tiny scale can overflow the midpoint and width, or round their
      // difference to zero at a cell edge. Standardize the edges first.
      const double upper=x+1;
      const double b=upper-x==1 ? dnorm_standardize(x,1,mean,sd) : ((x-mean)+1)/sd;
      lp=dnorm_interval(dnorm_standardize(x,0,mean,sd),b);
    } else if (w*(1+std::abs(mid))<1e-5)
      lp=-0.5*mid*mid-0.91893853320467274178-std::log(sd)+std::log1p(((mid*w)*(mid*w)-w*w)/24);
    else if (std::abs(mid)>1e16) {
      const double near=std::abs(mid)-0.5*w;
      lp=special::fs_normal_p(near,false,true)+special::log1mexp(-near*w-0.5*w*w);
    } else lp=dnorm_interval(dnorm_standardize(x,0,mean,sd),dnorm_standardize(x,1,mean,sd));
  }
  return log ? lp : std::exp(lp);
}
inline double pdnorm(double q, double mean, double sd, bool lower_tail = true, bool log_p = false) {
  if (!std::isfinite(mean) || !std::isfinite(sd) || sd <= 0 || std::isnan(q))
    return std::numeric_limits<double>::quiet_NaN();
  return special::fs_normal_p(dnorm_standardize(std::floor(q),1,mean,sd),lower_tail,log_p);
}
inline double qdnorm(double p, double mean, double sd, bool lower_tail = true, bool log_p = false) {
  const double lp = log_p ? p : std::log(p);
  if (std::isnan(lp) || lp > 0 || (!log_p && p < 0) || !std::isfinite(mean) || !(sd > 0) || !std::isfinite(sd))
    return std::numeric_limits<double>::quiet_NaN();
  const double z = mean + sd*special::fs_normal_q(lp,lower_tail);
  if (lp==-INFINITY || lp==0) return z;
  const auto search=[&]() {
    return special::discrete_signed_search(mean,std::max(1.0,sd),[&](double k) {
      const double f=pdnorm(k,mean,sd,lower_tail,log_p);
      return special::discrete_reached(f,p,lower_tail,log_p);
    });
  };
  const auto nearest=[&](double found) {
    return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pdnorm(x,mean,sd,lower_tail,log_p);});
  };
  if (!std::isfinite(z) || std::abs(z)>=9007199254740992.0) return nearest(search());
  double q=std::ceil(z)-1;
  const auto hit=[&](double x) {
    return special::discrete_reached(pdnorm(x,mean,sd,lower_tail,log_p),p,lower_tail,log_p);
  };
  for(int i=0;i<2 && hit(q)==0;++i) q+=1;
  for(int i=0;i<2 && hit(q-1)==1;++i) q-=1;
  if(hit(q)<0 || hit(q-1)<0) return std::numeric_limits<double>::quiet_NaN();
  if(q-1==q || hit(q)!=1 || hit(q-1)!=0) return nearest(search());
  return nearest(q);
}
template <typename Rng> inline double rdnorm(Rng &rng, double mean, double sd) {
  if (!std::isfinite(mean) || !std::isfinite(sd) || !(sd>0)) return std::numeric_limits<double>::quiet_NaN();
  return std::floor(mean+sd*rng.rnorm());
}
}}
