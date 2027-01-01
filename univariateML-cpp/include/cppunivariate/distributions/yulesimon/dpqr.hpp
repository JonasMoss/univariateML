// Yule--Simon beta tail, with stable log gamma increments from beta-NB.
#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../bnbinom/dpqr.hpp"
namespace cppunivariate {
namespace yulesimon_detail {
inline bool valid(double rho) { return rho>0 && std::isfinite(rho); }
// log P(X>k) = log Gamma(k+1) Gamma(rho+1)/Gamma(k+rho+1).
inline double logtail(double k,double rho) {
  if (k<=32) {
    CPPUNIV_EXTENDED_REAL out=0;
    for (int j=1;j<=k;++j) out-=std::log1p(static_cast<CPPUNIV_EXTENDED_REAL>(rho)/j);
    return static_cast<double>(out);
  }
  const CPPUNIV_EXTENDED_REAL a=std::min(static_cast<CPPUNIV_EXTENDED_REAL>(k),static_cast<CPPUNIV_EXTENDED_REAL>(rho));
  const CPPUNIV_EXTENDED_REAL b=std::max(static_cast<CPPUNIV_EXTENDED_REAL>(k),static_cast<CPPUNIV_EXTENDED_REAL>(rho));
  // The shared increment can lose a tiny result when equal Stirling
  // corrections are subtracted. For a/b tiny, integrate digamma locally;
  // the omitted cubic term is O(a^3/b^2).
  const CPPUNIV_EXTENDED_REAL increment=a/b<CPPUNIV_EXTENDED_LITERAL(1e-8,1e-8L) ?
    a*special::digamma(static_cast<double>(b+1))+
      CPPUNIV_EXTENDED_LITERAL(.5,.5L)*a*a*special::trigamma(static_cast<double>(b+1)) :
    bnbinom_detail::increment(1+b,a);
  return static_cast<double>((a<=CPPUNIV_EXTENDED_LITERAL(1e-7,1e-7L) ? -CPPUNIV_EXTENDED_LITERAL(0.5772156649015328606,0.5772156649015328606L)*a+CPPUNIV_EXTENDED_LITERAL(0.8224670334241132182,0.8224670334241132182L)*a*a : libm::lgamma(1+a))-increment);
}
// P(X>k) without a logarithm, or 0 where a factor leaves the normal range or
// the shape is not small beside k. The caller then uses logtail.
inline double tail(double k,double rho) {
  const double z=k+1, t=rho/z;
  const bool expand=rho<=100 && t<=.1;
  if (k<=32 || (k<=1000 && !expand)) return bnbinom_detail::unit_tail_product(static_cast<int>(k),1,rho);
  if (!expand) return 0;
  // Gamma(z)/Gamma(z+rho)=z^-rho*exp(-excess), with excess about rho^2/(2z).
  double power=t,series=0;
  for (int j=2;j<=20 && power!=0;++j) {series+=(j%2 ? 1.0 : -1.0)*power/j;power*=t;}
  const double excess=rho*series+(rho-.5)*std::log1p(t)+
      special::density_stirling_remainder(z+rho)-special::density_stirling_remainder(z);
  const double scale=libm::pow(z,-rho), out=scale*(std::tgamma(1+rho)*std::exp(-excess));
  return std::isnormal(scale) && std::isnormal(out) ? out : 0;
}
}
namespace distributions {
inline double dyulesimon(double x,double rho,bool log=false) {
  if (!yulesimon_detail::valid(rho) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x) || x<1 || x!=std::floor(x)) return log ? special::kNegInf : 0;
  const double ratio=x/rho;
  const double factor=std::isfinite(ratio) ? -std::log1p(ratio) : std::log(rho)-std::log(x);
  const double lp=yulesimon_detail::logtail(x-1,rho)+factor;
  return log ? lp : std::exp(lp);
}
inline double pyulesimon(double q,double rho,bool lower_tail=true,bool log_p=false) {
  if (!yulesimon_detail::valid(rho) || std::isnan(q)) return special::kNaN;
  if (q<1) return lower_tail ? (log_p ? special::kNegInf : 0) : (log_p ? 0 : 1);
  if (!std::isfinite(q)) return lower_tail ? (log_p ? 0 : 1) : (log_p ? special::kNegInf : 0);
  const double k=std::floor(q), upper=yulesimon_detail::tail(k,rho);
  // Above one half the lower tail needs the complement's own small logarithm.
  if (upper>0 && upper<=.5) return special::small_tail_probability(upper,false,lower_tail,log_p);
  return special::tail_probability(special::tails_from_log(yulesimon_detail::logtail(k,rho),false),lower_tail,log_p);
}
inline double yulesimon_quantile(double p,double rho,bool lower_tail,bool log_p,bool fuzz) {
  if (!yulesimon_detail::valid(rho) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  if (p==(log_p ? special::kNegInf : 0)) return lower_tail ? 1 : special::kPosInf;
  if (p==(log_p ? 0 : 1)) return lower_tail ? special::kPosInf : 1;
  const double found=special::discrete_search(1,special::kPosInf,[&](double k) {
    const double f=pyulesimon(k,rho,lower_tail,log_p);
    return special::discrete_reached(f,p,lower_tail,log_p,fuzz);
  });
  if(!fuzz) return found;
  return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pyulesimon(x,rho,lower_tail,log_p);});
}
inline double qyulesimon(double p,double rho,bool lower_tail=true,bool log_p=false) {
  return yulesimon_quantile(p,rho,lower_tail,log_p,true);
}
template <typename Rng> inline double ryulesimon(Rng &rng,double rho) { return yulesimon_quantile(rng.runif(0,1),rho,true,false,false); }
}
}
