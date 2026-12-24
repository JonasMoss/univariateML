#pragma once
#include <algorithm>
#include "../../special/tails.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate {
namespace tlambda_detail {
inline bool valid(double mu,double sigma,double lambda) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma>0 && std::isfinite(lambda);
}
inline double log1mexp(double l) {
  return special::tails_from_log(l,true).upper;
}
inline double logadd(double a,double b) {
  const double m=std::max(a,b);
  return m==INFINITY ? m : m+std::log1p(std::exp(-std::abs(a-b)));
}
// log((exp(z)-1)/z), including its analytic value at zero.
inline double logexprel(double z) {
  if(std::abs(z)<1e-5) return z/2+z*z/24-z*z*z*z/2880;
  if(z>50) return z+std::log1p(-std::exp(-z))-std::log(z);
  return std::log(std::expm1(z)/z);
}
// log |Q(u)| for log(u)<=log(1/2); scale and location omitted.
inline double logmag_from_logs(double lu,double lv,double lambda) {
  const double delta=lv-lu;
  if(delta==0) return -INFINITY;
  if(lambda*delta>1e-5) return lambda*lv+std::log(-std::expm1(-lambda*delta))-std::log(lambda);
  if(lambda*delta< -1e-5) return lambda*lu+std::log(-std::expm1(lambda*delta))-std::log(-lambda);
  return lambda*lv+std::log(delta)+logexprel(-lambda*delta);
}
inline double logmag(double lu,double lambda) {
  return logmag_from_logs(lu,std::log1p(-std::exp(lu)),lambda);
}
inline double logderiv_from_logs(double lu,double lv,double lambda) {
  if(lambda==1) return std::log(2.0);
  return logadd((lambda-1)*lu,(lambda-1)*lv);
}
// log(u*D) with D=u^(lambda-1)+v^(lambda-1). Adding log(u) to log(D) instead
// would leave only rounding noise for a tail far below exp(-1e16).
inline double logderiv_scaled(double lu,double lv,double lambda) {
  return logadd(lambda*lu,lu+(lambda-1)*lv);
}
inline double logderiv(double lu,double lambda) {
  return logderiv_from_logs(lu,std::log1p(-std::exp(lu)),lambda);
}
// Endpoint deficit 1-lambda*|Q(u)|, without subtracting nearly equal values.
inline double logdeficit(double lu,double lambda) {
  const double a=(lu< -36 && std::log(lambda)+lu< -32)
    ? std::log(lambda)+lu
    : std::log(-std::expm1(lambda*std::log1p(-std::exp(lu))));
  return logadd(a,lambda*lu);
}
// Invert on the smaller tail in t=-log(u). Newton is bracketed in log space.
inline double logsmall_log(double target,double lambda,double logslack=std::numeric_limits<double>::quiet_NaN()) {
  if(target==-INFINITY) return -std::log(2.0);
  if(lambda>0 && !std::isnan(logslack) && logslack==-INFINITY) return -INFINITY;
  if(lambda>0 && std::isnan(logslack) && target>=-std::log(lambda)) return -INFINITY;
  if(lambda==0) {const double z=std::exp(target);return -(z+std::log1p(std::exp(-z)));}
  // Q(u)=(2u-1)/(u(1-u)) at lambda=-1: stable quadratic root.
  if(lambda== -1) return std::log(2.0)-logadd(logadd(target,std::log(2.0)),.5*logadd(2*target,std::log(4.0)));
  if(lambda>0 && std::log(lambda)+target> -std::log(2.0)) {
    const double goal=std::isnan(logslack)?std::log(-std::expm1(std::log(lambda)+target)):logslack;
    double lo=std::log(2.0),hi=2;
    while(logdeficit(-hi,lambda)>goal) {
      if(hi==std::numeric_limits<double>::max()) return -INFINITY;
      hi=hi>std::numeric_limits<double>::max()/2?std::numeric_limits<double>::max():2*hi;
    }
    double t=lo+(hi-lo)/2;
    for(int k=0;k<100;++k) {
      const double d=logdeficit(-t,lambda),f=d-goal;
      if(std::abs(f)<2e-14) break;
      if(f>0)lo=t;else hi=t;
      const double slope=std::exp(std::log(lambda)+logderiv_scaled(-t,std::log1p(-std::exp(-t)),lambda)-d);
      double next=t+f/slope;
      if(!(next>lo && next<hi) || !std::isfinite(next)) next=lo+(hi-lo)/2;
      if(std::abs(next-t)<2e-14*(1+t)) {t=next;break;}
      t=next;
    }
    return -t;
  }
  double lo=std::log(2.0),hi=2;
  while(logmag(-hi,lambda)<target) {
    if(hi==std::numeric_limits<double>::max()) return -INFINITY;
    hi=hi>std::numeric_limits<double>::max()/2?std::numeric_limits<double>::max():2*hi;
  }
  double t=lo+(hi-lo)/2;
  for(int k=0;k<100;++k) {
    const double lv=std::log1p(-std::exp(-t));
    const double magnitude=logmag_from_logs(-t,lv,lambda);
    const double f=magnitude-target;
    if(std::abs(f)<2e-14) break;
    if(f>0) hi=t; else lo=t;
    const double slope=std::exp(logderiv_scaled(-t,lv,lambda)-magnitude);
    double next=t-f/slope;
    if(!(next>lo && next<hi) || !std::isfinite(next)) next=lo+(hi-lo)/2;
    if(std::abs(next-t)<2e-14*(1+t)) {t=next;break;}
    t=next;
  }
  return -t;
}
inline double logsmall(double z,double lambda) {return logsmall_log(std::log(std::abs(z)),lambda);}
inline double slack(double x,double mu,double sigma,double lambda) {
  return sigma*special::support_residual(x,mu,sigma,x>mu?-lambda:lambda);
}
// The deficit 1-lambda*|z| itself, and log(lambda*|z|) from it near the edge.
inline double deficit(double x,double mu,double sigma,double lambda) {
  return lambda>0 ? special::support_residual(x,mu,sigma,x>mu?-lambda:lambda) : 1;
}
inline double log_edge_share(double x,double mu,double sigma,double lambda,double gap) {
  if(gap<.5) return std::log1p(-gap);
  const double share=std::abs(special::support_offset(x,mu,sigma,lambda));
  return std::isnormal(share) ? std::log(share)
      : special::log_abs_difference(x,mu)-std::log(sigma)+std::log(lambda);
}
inline double logstandard(double x,double mu,double sigma) {
  const double delta=x-mu;
  return (std::isfinite(delta)?std::log(std::abs(delta)):std::log(std::abs(x/2-mu/2))+std::log(2.0))-std::log(sigma);
}
}
namespace distributions {
inline double qtlambda(double p,double mu=0,double sigma=1,double lambda=0,bool lower_tail=true,bool log_p=false) {
  if(!tlambda_detail::valid(mu,sigma,lambda) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return std::numeric_limits<double>::quiet_NaN();
  double lp=log_p?p:std::log(p),lq=log_p?tlambda_detail::log1mexp(p):std::log1p(-p);
  if(!lower_tail) std::swap(lp,lq);
  if(!log_p && p==0.5) return mu;
  const auto odds=special::two_word::log_odds(p,lower_tail,log_p);
  const bool left=odds.high<0;
  const double lu=std::min(lp,lq);
  if(lu==-INFINITY && lambda>0) {
    const double width=sigma/lambda;
    return std::isfinite(width)?mu+(left?-width:width):2*(mu/2+(left?-1.0:1.0)*((sigma/2)/lambda));
  }
  if(lu==-INFINITY) return left?-INFINITY:INFINITY;
  // |Q| = v^lambda*(1-exp(-lambda*d))/lambda for the larger tail v and the
  // absolute log odds d, which keeps its relative accuracy at the median.
  namespace tw=special::two_word;
  const auto d=left ? tw::negative(odds) : odds;
  const auto power=tw::multiply({lambda,0},tw::log_probability(p,left==lower_tail,log_p));
  const auto z=tw::multiply({-lambda,0},d);
  double x;
  if(z.high<600) {
    const auto ratio=std::abs(z.high)<1e-40 ? d : tw::divide(tw::expm1(z),{-lambda,0});
    const auto magnitude=tw::multiply(tw::exp(power),ratio);
    x=std::isnormal(magnitude.high) ? tw::affine(left?-mu:mu,sigma,magnitude)
        : tw::shifted_power(left?-mu:mu,sigma,tw::add(power,tw::log(ratio)),1);
  } else {
    x=tw::shifted_power(left?-mu:mu,sigma,
        tw::add(tw::add(power,z),tw::negative(tw::log(-lambda))),1);
  }
  return left?-x:x;
}
inline double ptlambda(double q,double mu=0,double sigma=1,double lambda=0,bool lower_tail=true,bool log_p=false) {
  if(!tlambda_detail::valid(mu,sigma,lambda) || std::isnan(q)) return std::numeric_limits<double>::quiet_NaN();
  const double gap=tlambda_detail::deficit(q,mu,sigma,lambda);
  const double lu=std::isinf(q) || gap<=0 ? -INFINITY : tlambda_detail::logsmall_log(tlambda_detail::logstandard(q,mu,sigma),lambda,lambda>0?std::log(gap):std::numeric_limits<double>::quiet_NaN());
  // The quotient can underflow to zero where a steep member is already in its tail.
  const bool small=(q<=mu)==lower_tail;
  if(log_p) return small ? lu : std::log1p(-std::exp(lu));
  return small ? std::exp(lu) : -std::expm1(lu);
}
inline double dtlambda(double x,double mu=0,double sigma=1,double lambda=0,bool log=false) {
  if(!tlambda_detail::valid(mu,sigma,lambda) || std::isnan(x)) return std::numeric_limits<double>::quiet_NaN();
  // Keep the established one-sided density at the rounded q(0/1) endpoints
  // of finite-density members. A width below the spacing of the doubles near mu
  // rounds both endpoints onto mu, whose density is central. Do not apply this
  // alias to lambda<1 either: its near-endpoint log density must retain the
  // exact affine residual.
  if(lambda>=1 && std::isfinite(x) && x!=mu) {
    const double width=sigma/lambda;
    if(width>0 && (x==mu-width || x==mu+width)) {
      const double ld=-std::log(sigma)-(lambda==1?std::log(2.0):0);
      return log?ld:std::exp(ld);
    }
  }
  const double gap=tlambda_detail::deficit(x,mu,sigma,lambda);
  const double lz=tlambda_detail::logstandard(x,mu,sigma);
  if(!std::isfinite(x) || (lambda>0 && gap<0)) return log?-INFINITY:0;
  double ld;
  if(lambda==1 || lambda==2) ld=-std::log(sigma)-(lambda==1?std::log(2.0):0);
  else if(lambda>0 && gap==0) ld=lambda<1?-INFINITY:-std::log(sigma);
  else {
    const double lu=tlambda_detail::logsmall_log(lz,lambda,lambda>0?std::log(gap):std::numeric_limits<double>::quiet_NaN());
    if(lambda>2) {
      // Tails u<v: v^lambda=lambda*|z|+u^lambda, so u^(lambda-1)+v^(lambda-1)
      // follows without (lambda-1)*log(v), where a large lambda would
      // multiply the rounding of the inverted tail.
      const double lv=std::log1p(-std::exp(lu));
      const double lw=tlambda_detail::log_edge_share(x,mu,sigma,lambda,gap);
      ld=-std::log(sigma)-(1-1/lambda)*tlambda_detail::logadd(lw,lambda*lu)
          -std::log1p(std::exp((lambda-1)*(lu-lv)));
    } else ld=-std::log(sigma)-tlambda_detail::logderiv(lu,lambda);
  }
  return log?ld:std::exp(ld);
}
template<class RNG>
inline double rtlambda(RNG& rng,double mu=0,double sigma=1,double lambda=0) {
  return qtlambda(rng.runif(0.0,1.0),mu,sigma,lambda);
}
}
}
