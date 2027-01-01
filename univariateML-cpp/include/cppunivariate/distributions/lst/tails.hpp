#pragma once
#include "../../core/libm.hpp"
#include "../../special/beta_tails.hpp"
#include "../../special/tails.hpp"
namespace cppunivariate { namespace student_detail {
inline double softplus(double x) { return missing_detail::softplus(x); }
inline double logmode(double df) {
  return special::log_t_mode(df);
}
inline double density_penalty(double logabsx,double df,double log_df) {
  const double t=2*logabsx-log_df;
  // Avoid a subnormal softplus which is subsequently multiplied by df.
  return t < -36 ? std::exp(2*logabsx-std::log(2.0))*(1+1/df)
      : 0.5*(df+1)*softplus(t);
}
inline double logdensity_log(double logabsx,double df) {
  return logmode(df)-density_penalty(logabsx,df,std::log(df));
}
// P(|T|<=x)/2 for df>=1e8 and x<=.7 by the density series; NaN if it has not
// converged. Subtracting a tail from 1/2 would lose the small central mass.
inline double central_half(double x,double df);
// Upper tail for df>=1e8 at z>=0, front*exp(-penalty), and its ratio to the
// density of z. square replaces df in the odds z^2/df, so z is the variable
// T*sqrt(square/df). The beta coordinate 1/(1+z^2/df) rounds to one here, and
// the tail raises it to the power df/2. Instead the tail over the density is
//   int_0^inf exp(-(df+1)/2*log1p(((z+s)^2-z^2)/(square+z^2))) ds,
// whose integrand has no cancellation. In units of the larger of its slope at
// zero and sqrt(df+1) the exponent grows linearly or quadratically with about
// unit rate, so ten points on panels of width 3/2 reach rounding error.
struct LargeTail {double front;missing_detail::Number penalty;double mills;};
inline LargeTail large_tail(missing_detail::Number z,double df,double square) {
  namespace cl=special::compensated_log;
  namespace gi=special::gamma_inverse;
  const LargeTail failed{special::kNaN,{special::kNaN,0},special::kNaN};
  if(!(z.high>=0 && std::isfinite(z.high))) return failed;
  const double h=std::hypot(std::sqrt(square),z.high),a=z.high/h;
  const double rate=std::sqrt(df+1)*std::max(a*std::sqrt(df+1),1.0);
  if(!std::isfinite(h) || !std::isfinite(rate)) return failed;
  const auto exponent=[&](double y) {
    const double u=y/rate,v=2*a+u,q=u*v;
    return .5*(((df+1)*u)*v)*(q<1e-8?1-.5*q:std::log1p(q)/q);
  };
  double sum=0,y=0;
  for(;y<150 && exponent(y)<41;y+=1.5)
    sum+=special::gauss10([&](double v) {return std::exp(-exponent(v));},y,y+1.5);
  if(!(y<150)) return failed;
  const double mills=h*(sum/rate);
  const double front=.3989422804014326779*std::exp(special::log_half_gamma_correction(df))
      *(square==df?mills:std::sqrt(df/square)*mills);
  // penalty=(df+1)/2*log1p(r), r=z^2/square. A power of two keeps z^2 in range.
  const auto power=cl::multiply(cl::sum(df,1),{.5,0});
  int e=0;std::frexp(z.high,&e);
  const missing_detail::Number scaled{std::scalbn(z.high,-e),std::scalbn(z.low,-e)};
  const auto odds=cl::divide(cl::multiply(scaled,scaled),{square,0});
  const double r=std::scalbn(odds.high,2*e);
  missing_detail::Number penalty;
  if(r<1e-17) {
    // log1p(r)=r*(1-r/2), and r itself may leave the normal range.
    const auto product=cl::multiply(cl::multiply(power,odds),{1,-.5*r});
    penalty={std::scalbn(product.high,2*e),std::scalbn(product.low,2*e)};
  } else if(r<1e280)
    penalty=cl::multiply(power,gi::log1p({r,std::scalbn(odds.low,2*e)}));
  else penalty=cl::multiply(power,cl::add(gi::natural_log(odds),cl::multiply(cl::log_two(),{2.0*e,0})));
  return {front,penalty,mills};
}
inline missing_detail::BetaTail large_upper(missing_detail::Number z,double df,double square) {
  namespace cl=special::compensated_log;
  const auto t=large_tail(z,df,square);
  const double e=std::exp(-t.penalty.high);
  if(e>1e-280) return {t.front*libm::fma(e,-t.penalty.low,e),{0,0},false,false};
  return {special::kNaN,cl::add(special::gamma_inverse::natural_log({t.front,0}),cl::negative(t.penalty)),false,true};
}
inline double probability_log(double logabsx,bool negative,double df,bool lower,bool logp) {
  if(std::isnan(logabsx)) return special::kNaN;
  if(logabsx==special::kNegInf) return logp ? -std::log(2.0) : 0.5;
  if(df>=1e8 && logabsx<=std::log(std::numeric_limits<double>::max())) {
    auto tail=large_upper({std::exp(logabsx),0},df,df);
    tail.lower=negative;
    return tail.probability(lower,logp);
  }
  const double t=2*logabsx-std::log(df);
  const double lp=-std::log(2.0)+missing_detail::beta_log(
      -softplus(t),-softplus(-t),df/2,0.5,true);
  return special::tail_probability(special::tails_from_log(lp,negative),lower,logp);
}
// Smaller of P(|T|<=|z|) and P(|T|>|z|), from two-word z. square replaces df
// in the odds z^2/df. The tail is NaN where the caller must use logarithms.
inline missing_detail::BetaTail two_sided(missing_detail::Number z,double df,double square) {
  namespace cl=special::compensated_log;
  const missing_detail::BetaTail failed{special::kNaN,{0,0},false,false};
  if(!(std::abs(z.high)>1e-305 && std::isfinite(z.high))) return failed;
  if(z.high<0) z=cl::negative(z);
  if(df>=1e8) {
    const double x=square==df?z.high:z.high*std::sqrt(df/square);
    if(x<=.67) return {2*central_half(x,df),{0,0},true,false};
    auto tail=large_upper(z,df,square);
    tail.natural*=2;
    tail.log=cl::add(tail.log,cl::log_two());
    return tail;
  }
  // z^2/df=(z/m)^2*(m^2/df) with a power of two m keeps the square in range.
  int exponent=0;std::frexp(z.high,&exponent);
  const missing_detail::Number scaled{std::scalbn(z.high,-exponent),std::scalbn(z.low,-exponent)};
  const auto odds=cl::divide(cl::multiply(scaled,scaled),{square,0});
  const double high=std::scalbn(odds.high,2*exponent);
  if(high>1e-280 && high<1e280) {
    const missing_detail::Number r{high,std::scalbn(odds.low,2*exponent)},total=cl::add({1,0},r);
    const bool lower=high<=1;
    return missing_detail::beta_tail(lower?cl::divide(r,total):cl::divide({1,0},total),lower,.5,df/2);
  }
  const auto logit=cl::add(cl::logarithm(odds),cl::multiply(cl::log_two(),{2.0*exponent,0}));
  const bool lower=high<1;
  return missing_detail::beta_leading_tail(lower?logit:cl::negative(logit),lower,lower?.5:df/2,lower?df/2:.5);
}
// Student probability at distance/scale, where square replaces df in the odds.
inline double probability(double x,double location,double scale,double df,double square,bool lower,bool logp) {
  namespace cl=special::compensated_log;
  const auto z=cl::divide(cl::sum(x,-location),{scale,0});
  const bool negative=x<location;
  auto tail=two_sided(z,df,square);
  if(tail.in_log?!std::isnan(tail.log.high):!std::isnan(tail.natural)) {
    if(tail.lower) {
      // P(T>|z|)=(1-central)/2, so the central mass stays in natural form.
      const double central=tail.in_log?std::exp(tail.log.high):tail.natural;
      const double value=lower!=negative?.5+.5*central:.5-.5*central;
      if(!std::isnan(value)) return !logp?value:lower!=negative
          ?-.69314718055994530942+std::log1p(central):-.69314718055994530942+std::log1p(-central);
    } else {
      tail.natural*=.5;
      tail.log=cl::add(tail.log,cl::negative(cl::log_two()));
      tail.lower=negative;
      const double value=tail.probability(lower,logp);
      if(!std::isnan(value)) return value;
    }
  }
  return probability_log(special::log_abs_difference(x,location)-std::log(scale)
      +(square==df?0:0.5*(std::log(df)-std::log(square))),negative,df,lower,logp);
}
inline double central_half(double x,double df) {
  const double x2=x*x;
  double term=1,sum=1;
  for(int k=1;k<=32;++k) {
    term*=-.5*(1+(2*k-1)/df)*x2/k;
    const double delta=term/(2*k+1);sum+=delta;
    if(std::abs(delta)<std::abs(sum)*2e-17)
      return .3989422804014326779*std::exp(special::log_half_gamma_correction(df))*x*sum;
  }
  return special::kNaN;
}
// scale*sqrt(square/df)*|T| at a probability of |T|. The square of T has beta
// odds T^2/df with shapes 1/2 and df/2, so the multiplier of those odds is
// passed exactly instead of through log(df).
inline double radius(const missing_detail::BetaTarget &target,double df,double scale,double square) {
  namespace cl=special::compensated_log;
  if(target.small==0 && !target.log_p) return target.small_lower?0:special::kPosInf;
  if(df<1e8) {
    const auto lp=target.log_tail(target.small_lower);
    if(lp.high==special::kNegInf) return target.small_lower?0:special::kPosInf;
    // The radius is proportional to so small a central mass and underflows.
    if(target.small_lower && lp.high<-1e5) return 0;
    const double t=missing_detail::beta_logit_q(lp.high,.5,df/2,target.small_lower);
    if(std::isnan(t)) return t;
    return missing_detail::scaled_root_odds(scale,square,missing_detail::beta_polish(t,target,.5,df/2));
  }
  if(target.small_lower && target.small<=.5) {
    const double unit=square==df?scale:scale*std::sqrt(square/df);
    const double half=target.small/2;
    double x=target.small*1.2533141373155002512;
    for(int i=0;i<40;++i) {
      const double mass=central_half(x,df);
      if(std::isnan(mass)) return mass;
      // The normal density is the slope to relative order 1/df.
      const double step=(half-mass)/(.3989422804014326779*std::exp(-.5*x*x));
      x+=step;
      if(std::abs(step)<=1e-12*x) break;
    }
    return unit*x;
  }
  // Solve for the upper tail of T. Its logarithm is concave in log(x), so
  // Newton is monotone after at most one step. The start has the normal
  // penalty at the normal quantile z: (df/2)*log1p(x^2/square)=z^2/2.
  const auto lp=target.log_tail(false);
  if(lp.high==special::kNegInf) return special::kPosInf;
  const auto wanted=cl::add(lp,cl::negative(cl::log_two()));
  const double z=special::normal_upper_start(wanted.high),growth=std::expm1(z*z/df);
  double x=std::isfinite(growth)?std::sqrt(square)*std::sqrt(growth):std::sqrt(square)*std::exp(.5*z*z/df);
  if(!(x>.1*std::sqrt(square/df))) x=.1*std::sqrt(square/df);
  if(std::isinf(x)) return special::kPosInf;
  for(int i=0;i<60;++i) {
    const auto t=large_tail({x,0},df,square);
    const auto gap=cl::add({std::log(t.front),0},cl::negative(cl::add(t.penalty,wanted)));
    const double step=(gap.high+gap.low)*(t.mills/x);
    if(std::isnan(step)) return special::kNaN;
    // The neglected second-order term is about df*step^2/2 in log(x).
    if(std::abs(step)<1e-9 && std::abs(gap.high)<1e-6) return libm::fma(scale*x,step,scale*x);
    x*=std::exp(step);
    if(!std::isfinite(x)) return x;
  }
  return special::kNaN;
}
inline double quantile(double p,double df,bool lower,bool logp,double scale=1,double square=0) {
  if(std::isnan(p) || (logp?p>0:(p<0||p>1))) return special::kNaN;
  if(!logp && p==0.5) return 0;
  if(p==(logp?special::kNegInf:0)) return lower?special::kNegInf:special::kPosInf;
  if(p==(logp?0:1)) return lower?special::kPosInf:special::kNegInf;
  // Double the smaller tail of T to get the upper tail of |T|. Near the
  // median the complement keeps the offset of a rounded log(1/2).
  const double offset=special::probability_offset(p,logp);
  const bool left=(offset<0)==lower;
  const double tail=special::smaller_probability(p,offset<0?lower:!lower,lower,logp);
  const bool central=std::abs(offset)<.25;
  missing_detail::BetaTarget target{{2*tail,0},central?2*std::abs(offset):2*tail,central,false,false};
  if(central) target.p=special::compensated_log::sum(1,-target.small);
  else if(logp && offset<0)
    target.p=special::compensated_log::add({p,0},special::compensated_log::log_two()),target.log_p=true;
  const double magnitude=radius(target,df,scale,square==0?df:square);
  return left?-magnitude:magnitude;
}
} }
