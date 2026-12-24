// Logit-normal law: logit(X) is normal.
#pragma once
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include "../../special/compensated_log.hpp"
#include "../../special/three_word.hpp"
#include <cmath>
namespace cppunivariate {
namespace distributions {
inline double logitnorm_logtail(double z, bool lower) {
  return special::fs_normal_p(z,lower,true);
}

inline bool logitnorm_valid(double mu,double sigma) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma>0;
}
// z=(logit(x)-mu)/sigma with a bound on its error. An infinite z is exact in
// the limit once the sign of its numerator is certain; otherwise error=Inf.
struct LogitnormCoordinate {double value,error;};
inline LogitnormCoordinate logitnorm_scaled(double value,double error,double sigma) {
 const double z=value/sigma, eps=std::numeric_limits<double>::epsilon();
 if(std::isinf(z)) return {z,std::abs(value)>2*error ? 0 : special::kPosInf};
 return {z,error/sigma+8*eps*std::abs(z)};
}
// Precision 0, 1 and 2 form the numerator in one, two and three words. A tiny
// sigma magnifies the difference of nearly equal logit(x) and mu.
inline LogitnormCoordinate logitnorm_coordinate(double x,double mu,double sigma,int precision) {
 const double l=std::log(x),r=std::log1p(-x), size=std::abs(l)+std::abs(r)+std::abs(mu);
 if(x==.5) return logitnorm_scaled(-mu,0,sigma);
 if(precision==0) return logitnorm_scaled(l-r-mu,8*std::numeric_limits<double>::epsilon()*(1+size),sigma);
 if(precision==1) {
  namespace cl=special::compensated_log;
  const auto w=cl::add(cl::add(cl::logarithm(x),cl::negative(cl::logarithm(cl::sum(1,-x)))),{-mu,0});
  return logitnorm_scaled(w.high+w.low,cl::margin(size),sigma);
 }
 namespace tw=special::three_word;
 const auto w=tw::add(tw::add(tw::logarithm({x}),tw::negative(tw::logarithm(tw::add_scalar({1},-x)))),{-mu});
 return logitnorm_scaled(w.high+(w.low+w.tiny),tw::margin(size),sigma);
}
// The first precision whose error bound meets the contract; NaN if none does.
inline double dlogitnorm(double x,double mu,double sigma,bool log=false) {
  if (!logitnorm_valid(mu,sigma) || std::isnan(x)) return special::kNaN;
  if (x<=0 || x>=1) return log ? special::kNegInf : 0;
  const double l=std::log(x),r=std::log1p(-x),constant=-std::log(sigma)-.91893853320467274178-l-r;
  for(int precision=0;precision<3;++precision) {
    const auto z=logitnorm_coordinate(x,mu,sigma,precision);
    if(std::isinf(z.error)) continue;
    const double v=constant-(.5*z.value)*z.value;
    if(std::isinf(v) ? z.error<std::abs(z.value)
        : z.error*(std::abs(z.value)+z.error)<=1e-11*std::max(1.0,std::abs(v))) return log?v:std::exp(v);
  }
  return special::kNaN;
}
inline double logitnorm_probability_margin(LogitnormCoordinate coordinate,double selected) {
 double margin=coordinate.error*(1+std::abs(coordinate.value)+coordinate.error);
 if(selected>-.6931471805599453 && coordinate.error<std::abs(coordinate.value)) {
   const double radius=std::abs(coordinate.value)-coordinate.error;
   const double other=special::normal_log_upper(radius);
   if(other<-745)return 0;
   margin*=std::exp(other-special::log1mexp(other));
 }
 return margin;
}
inline double plogitnorm(double q,double mu,double sigma,bool lower_tail=true,bool log_p=false) {
  if (!logitnorm_valid(mu,sigma) || std::isnan(q)) return special::kNaN;
  if (q<=0 || q>=1) {
    const bool one=(q>=1)==lower_tail;
    return log_p ? (one ? 0 : special::kNegInf) : (one ? 1 : 0);
  }
  for(int precision=0;precision<3;++precision) {
    const auto z=logitnorm_coordinate(q,mu,sigma,precision);
    if(std::isinf(z.error)) continue;
    const double v=logitnorm_logtail(z.value,lower_tail);
    if(!log_p && std::abs(z.value)>40+z.error) return (z.value>0)==lower_tail ? 1 : 0;
    if(std::isinf(v) ? z.error<std::abs(z.value) : logitnorm_probability_margin(z,v)<=5e-11*(log_p?std::max(1.0,std::abs(v)):1))
      return log_p ? v : std::exp(v);
  }
  return special::kNaN;
}
inline double qlogitnorm(double p,double mu,double sigma,bool lower_tail=true,bool log_p=false) {
  if (!logitnorm_valid(mu,sigma) || std::isnan(p) || (log_p ? p>0 : p<0 || p>1)) return special::kNaN;
  if (p==(log_p ? special::kNegInf : 0)) return lower_tail ? 0 : 1;
  if (p==(log_p ? 0 : 1)) return lower_tail ? 1 : 0;
  const auto z=special::two_word::add({mu,0},special::two_word::multiply({sigma,0},special::two_word::normal_quantile(p,lower_tail,log_p)));
  if(std::isnan(z.high)) return special::kNaN;
  // The smaller odds r give the quantile as r/(1+r) or 1/(1+r).
  const auto r=special::two_word::exp(z.high>=0 ? special::two_word::negative(z) : z);
  return special::two_word::divide(z.high>=0 ? special::two_word::Number{1,0} : r,special::two_word::add({1,0},r)).high;
}
template <typename Rng>
inline double rlogitnorm(Rng &rng,double mu,double sigma) {
  if (!logitnorm_valid(mu,sigma)) return special::kNaN;
  const double z=mu+sigma*rng.rnorm();
  return z>=0 ? 1/(1+std::exp(-z)) : std::exp(z)/(1+std::exp(z));
}
}
}
