#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../pois/dpqr.hpp"
#include "../../special/compensated_log.hpp"
#include "../../special/poisson_difference.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
namespace cppunivariate {
namespace skellam_detail {
inline bool valid(double a,double b) {
  return std::isfinite(a) && std::isfinite(b) && a>=0 && b>=0;
}
inline double poisson_log(double k,double rate) {
  if(rate==0) return k==0 ? 0 : -INFINITY;
  if(k==0) return -rate;
  if(k<100) return static_cast<double>(-static_cast<CPPUNIV_EXTENDED_REAL>(rate)+k*std::log(static_cast<CPPUNIV_EXTENDED_REAL>(rate))-libm::lgamma(static_cast<CPPUNIV_EXTENDED_REAL>(k)+1));
  const CPPUNIV_EXTENDED_REAL n=k,a=rate,v=(a-n)/n,inv=1/n;
  CPPUNIV_EXTENDED_REAL dev;
  if(std::abs(v)<CPPUNIV_EXTENDED_LITERAL(0.001,0.001L)) {
    CPPUNIV_EXTENDED_REAL term=-v*v/2;dev=term;
    for(int j=3;j<16;++j) {term*=-v*(j-1)/j;dev+=term;}
    dev*=n;
  } else dev=n*std::log(a/n)+n-a;
  const CPPUNIV_EXTENDED_REAL correction=inv/12-inv*inv*inv/360+libm::pow(inv,5)/1260-libm::pow(inv,7)/1680;
  return static_cast<double>(dev-CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)*std::log(CPPUNIV_EXTENDED_LITERAL(6.283185307179586476925286766559,6.283185307179586476925286766559L)*n)-correction);
}
// Uniform Debye expansion for k>=0 and large r=2*half=hypot(k,2*sqrt(a*b)),
// regular also at k=0. The exponent is taken at the saddle of
// poisson_difference_tail, where nothing large cancels at any rates.
inline double saddle_logmass(double k,double a,double b) {
  namespace two=special::compensated_log;
  // The exponent scales with (k,a,b). Quarter them where a sum could overflow.
  const double unit=std::max(k,std::max(a,b))>0x1p1000 ? 4 : 1;
  k/=unit;a/=unit;b/=unit;
  const double half=std::hypot(.5*k,std::sqrt(a)*std::sqrt(b));
  const double order=.5*k/half,inverse=.5/half/unit;
  const double prefactor=-.5*(std::log(12.566370614359172954*unit)+std::log(half));
  const two::Number offset=two::add({k,0},two::negative(two::sum(a,-b)));
  const double excess=offset.high+offset.low;
  const double A=.5*k+half,B=(a/A)*b;  // tilted rates, A-B=k
  const double c=.5*k<=a ? std::log1p(excess/((a-.5*k)+half)) : special::log_positive_ratio(A,a);
  // rate*(exp(v)-1-v), with tilted=rate*exp(v)
  const auto part=[](double rate,double tilted,double v) {
    return std::abs(v)<1 ? ((rate*v)*special::gamma_centered::expm1_remainder_ratio(v))*v : (tilted-rate)-rate*v;
  };
  const double exponent=unit*((part(a,A,c)+part(b,B,-c))-c*excess);
  const double t2=order*order;
  const double u1=inverse*(3-5*t2)/24;
  const double u2=inverse*inverse*(81-462*t2+385*t2*t2)/1152;
  const double u3=inverse*inverse*inverse*(30375-369603*t2+765765*t2*t2-425425*t2*t2*t2)/414720;
  return exponent+prefactor+std::log1p(u1+u2+u3);
}
// Positive Bessel series centered at its largest term, or the expansion above.
inline double logmass(double k,double a,double b) {
  if (k<0) {k=-k;std::swap(a,b);}
  if (b==0) return poisson_log(k,a);
  if (a==0) return k==0 ? -b : -INFINITY;
  if(k>1e6 && b<=16 && a/k<2) {
    // Positive Poisson convolution; after j the remaining ratio is at
    // most (a/(k+j+1))*b/(j+1), decreasing to zero.
    double term=1,total=1;
    for(int j=0;j<1000;++j) {
      const double ratio=(a/(k+j+1))*b/(j+1);
      if(ratio<1 && term*ratio/(1-ratio)<total*2e-16)
        return distributions::dpois(k,a,true)-b+std::log(total);
      term*=ratio;total+=term;
    }
    return special::kNaN;
  }
  if(std::hypot(.5*k,std::sqrt(a)*std::sqrt(b))>5000) return saddle_logmass(k,a,b);
  const CPPUNIV_EXTENDED_REAL n=k,aa=a,bb=b,z=2*std::sqrt(aa)*std::sqrt(bb);
  const CPPUNIV_EXTENDED_REAL r=std::hypot(n,z);
  const CPPUNIV_EXTENDED_REAL product=aa*bb;
  const CPPUNIV_EXTENDED_REAL j=std::floor((z*z)/(2*(r+n)));
  const CPPUNIV_EXTENDED_REAL lp=-aa-bb+(j+n)*std::log(aa)+j*std::log(bb)
      -libm::lgamma(j+n+1)-libm::lgamma(j+1);
  CPPUNIV_EXTENDED_REAL total=1,term=1;
  for(CPPUNIV_EXTENDED_REAL h=j;h>0;--h) {term*=h*(h+n)/product;total+=term;if(term<total*CPPUNIV_EXTENDED_LITERAL(1e-20,1e-20L)) break;}
  term=1;
  bool converged=false;
  CPPUNIV_EXTENDED_REAL h=j+1;
  // Structural special-function guard, independent of fitting iterlim.
  for(int count=0;count<1000000;++count,++h) {
    term*=product/(h*(h+n));total+=term;
    if(!std::isfinite(term) || !std::isfinite(total))return special::kNaN;
    if(term<total*CPPUNIV_EXTENDED_LITERAL(1e-20,1e-20L)) {converged=true;break;}
  }
  if(!converged)return special::kNaN;
  return static_cast<double>(lp+std::log(total));
}
}
namespace distributions {
inline double dskellam(double x,double mu1,double mu2,bool log=false) {
  if(!skellam_detail::valid(mu1,mu2) || std::isnan(x)) return special::kNaN;
  if(!std::isfinite(x) || x!=std::floor(x)) return log ? -INFINITY : 0;
  const double lp=skellam_detail::logmass(x,mu1,mu2);
  return log ? lp : std::exp(lp);
}
inline double pskellam(double q,double mu1,double mu2,bool lower_tail=true,bool log_p=false) {
  if(!skellam_detail::valid(mu1,mu2) || std::isnan(q)) return special::kNaN;
  if(!std::isfinite(q)) {const bool one=(q>0)==lower_tail;return log_p ? (one?0:-INFINITY) : (one?1:0);}
  const double k=std::floor(q);
  // One Poisson count. Beyond its first value the sum below is sharper
  // than ppois, which keeps only the rounded log of a small tail.
  if(mu2==0 && (k<1 || mu1==0)) return ppois(k,mu1,lower_tail,log_p);
  if(mu1==0 && k>-2) return ppois(-k-1,mu2,!lower_tail,log_p);
  // Take the tail on the far side of the mean, so its saddle has c>0.
  namespace two=special::compensated_log;
  const two::Number offset=two::add({k,0},two::negative(two::sum(mu1,-mu2)));
  const bool lower=offset.high+offset.low<-.5;
  const auto tail=lower ? special::poisson_difference_tail(-k,two::negative(offset),mu2,mu1)
                        : special::poisson_difference_tail(k+1,two::add(offset,{1,0}),mu1,mu2);
  if(std::isnan(tail.log)) return special::kNaN;
  if(lower==lower_tail) return log_p ? tail.log : tail.natural;
  if(tail.natural<=.5) return log_p ? std::log1p(-tail.natural) : 1-tail.natural;
  return log_p ? special::log1mexp(tail.log) : -std::expm1(tail.log);
}

inline double qskellam(double p,double mu1,double mu2,bool lower_tail=true,bool log_p=false) {
  if(!skellam_detail::valid(mu1,mu2) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  if((log_p && p==-INFINITY) || (!log_p && p==0)) return lower_tail ? (mu2==0?0:-INFINITY) : (mu1==0?0:INFINITY);
  if((log_p && p==0) || (!log_p && p==1)) return lower_tail ? (mu1==0?0:INFINITY) : (mu2==0?0:-INFINITY);
  const double found=special::discrete_signed_search(mu1-mu2,std::max(1.0,std::hypot(std::sqrt(mu1),std::sqrt(mu2))),[&](double k) {
    return special::discrete_reached(pskellam(k,mu1,mu2,lower_tail,log_p),p,lower_tail,log_p);
  });
  return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pskellam(x,mu1,mu2,lower_tail,log_p);});
}
template<class RNG> inline double rskellam(RNG& rng,double mu1,double mu2) {
  if(!skellam_detail::valid(mu1,mu2)) return special::kNaN;
  const double positive=mu1==0 ? 0 : rng.rpois(mu1);
  const double negative=mu2==0 ? 0 : rng.rpois(mu2);
  return positive-negative;
}
}
}
