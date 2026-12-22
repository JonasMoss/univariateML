#pragma once
#include <map>
#include <array>
#include "../../core/precision.hpp"
#include "../pois/dpqr.hpp"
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
  if(k<100) return static_cast<double>(-static_cast<CPPUNIV_EXTENDED_REAL>(rate)+k*std::log(static_cast<CPPUNIV_EXTENDED_REAL>(rate))-std::lgamma(static_cast<CPPUNIV_EXTENDED_REAL>(k)+1));
  const CPPUNIV_EXTENDED_REAL n=k,a=rate,v=(a-n)/n,inv=1/n;
  CPPUNIV_EXTENDED_REAL dev;
  if(std::abs(v)<CPPUNIV_EXTENDED_LITERAL(0.001,0.001L)) {
    CPPUNIV_EXTENDED_REAL term=-v*v/2;dev=term;
    for(int j=3;j<16;++j) {term*=-v*(j-1)/j;dev+=term;}
    dev*=n;
  } else dev=n*std::log(a/n)+n-a;
  const CPPUNIV_EXTENDED_REAL correction=inv/12-inv*inv*inv/360+std::pow(inv,5)/1260-std::pow(inv,7)/1680;
  return static_cast<double>(dev-CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)*std::log(CPPUNIV_EXTENDED_LITERAL(6.283185307179586476925286766559,6.283185307179586476925286766559L)*n)-correction);
}
// Positive Bessel series centered at its largest term; uniform Debye
// expansion for large hypot(order,argument), regular also at order zero.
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
  const CPPUNIV_EXTENDED_REAL n=k,aa=a,bb=b,z=2*std::sqrt(aa)*std::sqrt(bb);
  const CPPUNIV_EXTENDED_REAL r=std::hypot(n,z);
  if (r>10000) {
    const CPPUNIV_EXTENDED_REAL t2=(n/r)*(n/r);
    const CPPUNIV_EXTENDED_REAL u1=(3-5*t2)/(24*r);
    const CPPUNIV_EXTENDED_REAL u2=(81-462*t2+385*t2*t2)/(1152*r*r);
    const CPPUNIV_EXTENDED_REAL u3=(30375-369603*t2+765765*t2*t2-425425*t2*t2*t2)/(414720*r*r*r);
    CPPUNIV_EXTENDED_REAL exponent=((n-(aa-bb))/r)*(n+(aa-bb))/(1+(aa+bb)/r)
        +n*(std::asinh((aa-bb)/z)-(std::isfinite(n/z) ? std::asinh(n/z) : std::log(n)-std::log(z)+std::log(static_cast<CPPUNIV_EXTENDED_REAL>(2))));
    const CPPUNIV_EXTENDED_REAL d=n-(aa-bb), scale=aa+bb;
    if(std::abs(d)<scale*.01) {
      // Taylor's integral form: exponent=-d^2 int_0^1 (1-t)/r(m+td) dt.
      // Composite Simpson, 256 panels. On |d|/scale<.01, the
      // fourth derivative bound gives relative error < 2e-15.
      CPPUNIV_EXTENDED_REAL integral=0;
      for(int j=0;j<=256;++j) {
        const CPPUNIV_EXTENDED_REAL t=static_cast<CPPUNIV_EXTENDED_REAL>(j)/256;
        integral+=(j==0||j==256?1:(j%2?4:2))*(1-t)/std::hypot(aa-bb+t*d,z);
      }
      exponent=-d*d*integral/(3*256);
    }
    return static_cast<double>(exponent-CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)*(std::log(CPPUNIV_EXTENDED_LITERAL(6.283185307179586476925286766559,6.283185307179586476925286766559L))+std::log(r))+std::log1p(u1+u2+u3));
  }
  const CPPUNIV_EXTENDED_REAL product=aa*bb;
  const CPPUNIV_EXTENDED_REAL j=std::floor((z*z)/(2*(r+n)));
  const CPPUNIV_EXTENDED_REAL lp=-aa-bb+(j+n)*std::log(aa)+j*std::log(bb)
      -std::lgamma(j+n+1)-std::lgamma(j+1);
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
inline double logadd(double a,double b) {
  if(a==-INFINITY) return b;
  if(b==-INFINITY) return a;
  return std::max(a,b)+std::log1p(std::exp(-std::abs(a-b)));
}
}
namespace distributions {
inline double dskellam(double x,double mu1,double mu2,bool log=false) {
  if(!skellam_detail::valid(mu1,mu2) || std::isnan(x)) return special::kNaN;
  if(!std::isfinite(x) || x!=std::floor(x)) return log ? -INFINITY : 0;
  const double lp=skellam_detail::logmass(x,mu1,mu2);
  return log ? lp : std::exp(lp);
}
inline double pskellam(double q,double mu1,double mu2,bool lower_tail=true,bool log_p=false);
inline double skellam_probability_uncached(double q,double mu1,double mu2,bool lower_tail=true,bool log_p=false) {
  if(!skellam_detail::valid(mu1,mu2) || std::isnan(q)) return special::kNaN;
  if(!std::isfinite(q)) {const bool one=(q>0)==lower_tail;return log_p ? (one?0:-INFINITY) : (one?1:0);}
  const double k=std::floor(q);
  if(mu2==0) return ppois(k,mu1,lower_tail,log_p);
  if(mu1==0) return ppois(-k-1,mu2,!lower_tail,log_p);
  if(!lower_tail) return pskellam(-k-1,mu2,mu1,true,log_p);
  if(mu1==0 && mu2==0) return log_p ? (k>=0?0:-INFINITY) : (k>=0?1:0);
  if(mu2==0 && k<0) return log_p ? -INFINITY : 0;
  if(mu1==0 && k>=0) return log_p ? 0 : 1;
  if(std::min(mu1,mu2)<=16 && std::max(mu1,mu2)>=1e6) {
    // Evaluate the smaller tail by positive masses, avoiding the
    // noncentral-chi-square mixture's large-rate cancellation.
    if(k>mu1-mu2) {
      const double other=pskellam(-k-1,mu2,mu1,true,true);
      const double value=special::log1mexp(other);
      return log_p?value:std::exp(value);
    }
    const double anchor=skellam_detail::logmass(k,mu1,mu2);
    if(!std::isfinite(anchor)) return special::kNaN;
    double sum=0,correction=0;
    for(int j=0;j<1000000;++j) {
      const double v=k-j, term=skellam_detail::logmass(v,mu1,mu2);
      const double weight=std::exp(term-anchor),adjusted=weight-correction,next_sum=sum+adjusted;
      correction=(next_sum-sum)-adjusted;sum=next_sum;
      if(!std::isfinite(sum)) return special::kNaN;
      const double total=anchor+std::log(sum);
      if(v<=0) {
        const double lr=std::log(mu2)-std::log1p(-v);
        if(lr<0 && term-total+lr-special::log1mexp(lr)<std::log(2e-14))
          return log_p?total:std::exp(total);
      }
      if(v-1==v) return special::kNaN;
      const double next=skellam_detail::logmass(v-1,mu1,mu2);
      const double lr=next-term;
      if(lr<0 && next-total-special::log1mexp(lr)<std::log(2e-14))
        return log_p?total:std::exp(total);
    }
    return special::kNaN;
  }
  const double prob=mu2==0 ? special::poisson_cdf(k,mu1,true) :
      mu1==0 ? special::poisson_cdf(-k-1,mu2,false) : k>=0 ? special::pnchisq(2*mu1,2*(k+1),2*mu2,false)
                        : special::pnchisq(2*mu2,-2*k,2*mu1,true);
  if(!log_p) return prob;
  if(prob>1e-280 && prob<=.5) return std::log(prob);
  // Near one, log(prob) keeps no digits of the complement: evaluate that tail.
  if(prob>.5) {
    const double other=pskellam(-k-1,mu2,mu1,true,false);
    return other<=.5 ? std::log1p(-other) : std::log(prob);
  }
  double total=-INFINITY;
  double v=k;
  int count=0;
  for(;count<1000000;++count,--v) {
    const double term=skellam_detail::logmass(v,mu1,mu2);
    total=skellam_detail::logadd(total,term);
    if(std::isnan(total)) return special::kNaN;
    // Skellam masses are log-concave (convolution of Poisson sequences).
    // Once descending, the next ratio bounds all remaining ratios.
    // I_(n+1)(z)/I_n(z) <= z/(2(n+1)), termwise in the
    // positive Bessel series. Thus negative-tail ratios are <= mu2/(1-v),
    // also when the next integer is not representable in binary64.
    if(v<=0) {
      const double lr=std::log(mu2)-std::log1p(-v);
      if(lr<0 && term-total+lr<=std::log(2e-16)+std::log1p(-std::exp(lr))) break;
    }
    if(v-1==v) return special::kNaN;
    const double next=skellam_detail::logmass(v-1,mu1,mu2);
    const double ratio=std::exp(next-term);
    if(ratio<1 && next-total<=std::log(2e-16)+std::log1p(-ratio)) break;
  }
  return count==1000000 ? special::kNaN : total;
}
inline double pskellam(double q,double mu1,double mu2,bool lower_tail,bool log_p) {
 if(!skellam_detail::valid(mu1,mu2) || !std::isfinite(q) ||
    !(std::min(mu1,mu2)<=16 && std::max(mu1,mu2)>=1e6))
   return skellam_probability_uncached(q,mu1,mu2,lower_tail,log_p);
 // Large-rate tail sums are expensive; preserve their bits across the many
 // repeated nodes of scalar inversions in a vector quantile call.
 static thread_local std::map<std::array<double,4>,double> cached;
 const std::array<double,4> key{{std::floor(q),mu1,mu2,lower_tail?1.:0.}};
 const auto found=cached.find(key);
 if(found!=cached.end()) return log_p?found->second:std::exp(found->second);
 const double value=skellam_probability_uncached(q,mu1,mu2,lower_tail,true);
 if(cached.size()>=4096) cached.clear();
 if(!std::isnan(value)) cached.emplace(key,value);
 return log_p?value:std::exp(value);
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
