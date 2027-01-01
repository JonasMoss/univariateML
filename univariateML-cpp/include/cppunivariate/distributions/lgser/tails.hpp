// Tails of the logarithmic series law, shared with its zero-modified form and
// the size-zero negative binomial.
#pragma once
#include "../../core/libm.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include <cmath>
namespace cppunivariate { namespace lgser_detail {
// log(theta) and -log(1-theta) beside theta. A caller that holds 1-theta, as
// the size-zero negative binomial does, supplies them because 1-theta rounds.
struct Law {
  double theta,log_theta,normalizer;
  bool exact; // theta itself is not rounded
  double power(double j) const { return exact ? libm::pow(theta,j) : std::exp(j*log_theta); }
};
inline Law law(double theta) { return {theta,std::log(theta),-std::log1p(-theta),true}; }
inline Law complement_law(double rest) {
  const double theta=1-rest;
  return {theta,std::log1p(-rest),-std::log(rest),1-theta==rest};
}
// sum_{j>=k} theta^(j-k)/j, for k>=1 and 0<theta<1. Each term is at most
// theta times the last, which bounds the rest of the series. NaN if no route closes.
inline double scaled_upper(double k,const Law &at) {
  const double theta=at.theta;
  if(theta<=.95) {
    // At such counts the denominators are equal to binary64 precision.
    if(k>1e20) return 1/k/(1-theta);
    double power=1,total=0,low=0;
    for(int i=0;i<2000;++i) {
      // A fresh power now and then stops the products from drifting.
      if(i%16==0) power=libm::pow(theta,static_cast<double>(i));
      const double term=power/(k+i),next=total+term;
      low+=special::addition_residual(total,term,next);
      total=next;power*=theta;
      if(term*theta<=total*1e-17*(1-theta)) return total+low;
    }
    return special::kNaN;
  }
  const double t=-at.log_theta, x=k*t;
  double e1;
  if(x<50) e1=std::exp(x)*special::expint_e1(x);
  else {
    // Stieltjes expansion of exp(x) E1(x): next term bounds error.
    double term=1,total=1;bool closed=false;
    for(int j=1;j<=200;++j) {
      const double next=-term*j/x;
      if(std::abs(next)<std::abs(total)*1e-17) {closed=true;break;}
      if(std::abs(next)>=std::abs(term)) break;
      total+=next;term=next;
    }
    if(!closed) return special::kNaN;
    e1=total/x;
  }
  // Integrate the coth partial-fraction expansion. After B6 the
  // signed remainder is bounded by the B8 term for every x>0.
  const double u=1/k;
  const double c2=(t+u)*u/12;
  const double c4=-(t*t*t+3*t*t*u+6*t*u*u+6*u*u*u)*u/720;
  const double c6=(libm::pow(t,5)+5*libm::pow(t,4)*u+20*libm::pow(t,3)*u*u+
    60*t*t*libm::pow(u,3)+120*t*libm::pow(u,4)+120*libm::pow(u,5))*u/30240;
  const double bound=libm::pow(t+7*u,7)*u/1209600;
  const double total=e1+(.5*u+c2+c4+c6);
  return bound>total*1e-12 ? special::kNaN : total;
}
// The smaller tail at an integer count q>=1, on the log scale if it underflows.
struct Tail {
  double natural,log;
  bool lower,in_log;
  double probability(bool lower_tail,bool log_p) const {
    if(in_log) return special::tail_probability(special::tails_from_log(log,lower),lower_tail,log_p);
    return special::small_tail_probability(natural,lower,lower_tail,log_p);
  }
  special::LogTails logs() const { return special::tails_from_log(in_log?log:std::log(natural),lower); }
};
inline Tail tail(double q,const Law &at) {
  const double k=q+1, theta=at.theta;
  if(k<200) {
    const int n=static_cast<int>(k)-1;
    double sum=0, correction=0, value=theta;
    for(int j=1;j<=n;++j) {
      if(j%16==0) value=at.power(j);
      const double y=value/j-correction, next=sum+y;
      correction=(next-sum)-y;sum=next;value*=theta;
    }
    if(sum<=.5*at.normalizer) return {sum/at.normalizer,0,true,false};
    // Add the masses up to 199 to a tail that starts far enough out for
    // the asymptotic route; smaller theta sums its own short series.
    if(theta>.95) {
      double upper=at.power(200)*scaled_upper(200,at);
      for(int j=199;j>n;--j) upper+=at.power(j)/j;
      return {upper/at.normalizer,0,false,false};
    }
  }
  const double scaled=scaled_upper(k,at);
  // The power itself must be normal: a tiny normalizer can lift a subnormal
  // one, which has already lost digits, back into the normal range.
  const double power=at.power(k), upper=power*(scaled/at.normalizer);
  if(std::isnormal(power) && std::isnormal(upper)) return {upper,0,false,false};
  return {0,k*at.log_theta+std::log(scaled)-std::log(at.normalizer),false,true};
}
} }
