// Beta negative binomial: gamma-ratio masses and controlled beta-mixture tails.
#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../../special/count_tails.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include <algorithm>
#include <cmath>
#include <limits>

namespace cppunivariate {
namespace bnbinom_detail {
inline CPPUNIV_EXTENDED_REAL stirling(CPPUNIV_EXTENDED_REAL z) {
  const CPPUNIV_EXTENDED_REAL t = 1/z, t2 = t*t;
  return t*(CPPUNIV_EXTENDED_LITERAL(1.,1.L)/12-t2*(CPPUNIV_EXTENDED_LITERAL(1.,1.L)/360-t2*(CPPUNIV_EXTENDED_LITERAL(1.,1.L)/1260-t2*(CPPUNIV_EXTENDED_LITERAL(1.,1.L)/1680-t2/1188))));
}
// log Gamma(z+h)/Gamma(z), avoiding subtraction of large log gammas.
inline CPPUNIV_EXTENDED_REAL increment(CPPUNIV_EXTENDED_REAL z, CPPUNIV_EXTENDED_REAL h) {
  CPPUNIV_EXTENDED_REAL correction = 0;
  while (z < 16) { correction -= std::log1p(h/z); z += 1; }
  return correction + h*std::log(z) + (z+h-CPPUNIV_EXTENDED_LITERAL(.5,.5L))*std::log1p(h/z)-h +
    stirling(z+h)-stirling(z);
}
inline CPPUNIV_EXTENDED_REAL zero(CPPUNIV_EXTENDED_REAL r, CPPUNIV_EXTENDED_REAL a, CPPUNIV_EXTENDED_REAL b) {
  if (r > b) std::swap(r,b);
  // Mixed Taylor difference of log Gamma. For (r+b)/a <= 1e-3,
  // the polygamma series gives a geometric majorant for omitted terms.
  if (a>=1e6 && (r+b)/a<=1e-3) {
    const CPPUNIV_EXTENDED_REAL u=r/a,v=b/a;
    CPPUNIV_EXTENDED_REAL total=0;
    for(int n=2;n<=12;++n) {
      CPPUNIV_EXTENDED_REAL cross=0,choose=1;
      for(int j=1;j<n;++j) {
        choose*=static_cast<CPPUNIV_EXTENDED_REAL>(n-j+1)/j;
        cross+=choose*libm::pow(u,j)*libm::pow(v,n-j);
      }
      const CPPUNIV_EXTENDED_REAL coefficient=a/(n*(n-1.0))+0.5/n;
      total+=(n%2?1:-1)*cross*coefficient;
    }
    // The first mixed Stirling correction has magnitude rb/(6a^3), with
    // relative error O((r+b)/a); include its convergent binomial series.
    CPPUNIV_EXTENDED_REAL corr=0;
    for(int n=2;n<=12;++n)
      corr+=(n%2?-1:1)*(libm::pow(u+v,n)-libm::pow(u,n)-libm::pow(v,n));
    return total-corr/(12*a);
  }
  CPPUNIV_EXTENDED_REAL correction = 0;
  while (a < 16) {
    correction += std::log(a/(a+r)) + std::log1p(r/(a+b));
    a += 1;
  }
  return correction - r*std::log1p(b/a) +
    (a+r-CPPUNIV_EXTENDED_LITERAL(.5,.5L))*std::log1p(r/a)-(a+b+r-CPPUNIV_EXTENDED_LITERAL(.5,.5L))*std::log1p(r/(a+b)) +
    stirling(a+r)-stirling(a)-stirling(a+b+r)+stirling(a+b);
}
inline double logpmf(int x, double r, double a, double b) {
  return static_cast<double>(zero(r,a,b)+increment(r,x)+increment(b,x)-
    increment(static_cast<CPPUNIV_EXTENDED_REAL>(a)+r+b,x)-special::lgamma(x+1.0));
}
inline bool valid(double r, double a, double b) {
  return r>0 && a>0 && b>0 && std::isfinite(r) && std::isfinite(a) && std::isfinite(b);
}
}
namespace bnbinom_detail {
// S(k)=product_{j=0}^k (r+j)/(r+a+j), the upper tail when one count shape is one,
// on its natural scale for r>0 and a>0.
// Rounding of each factor and product is collected to first order. Returns 0
// once the product leaves the normal range, where the log form takes over.
inline double unit_tail_product(int cells,double r,double a) {
  double out=1,low=0;
  for(int j=0;j<cells;++j) {
    const double top=r+j,top_low=special::addition_residual(r,j,top);
    const double bottom=top+a,bottom_low=special::addition_residual(top,a,bottom)+top_low;
    const double f=top/bottom,next=out*f;
    if(!std::isnormal(f) || !(next>=0x1p-1000) || !std::isfinite(bottom)) return 0;
    low+=(libm::fma(-f,bottom,top)-f*bottom_low+top_low)/top+libm::fma(out,f,-next)/next;
    out=next;
  }
  return libm::fma(out,low,out);
}
inline double log_mass(double x,double r,double a,double b) {
  return std::min(0.,special::count_tails::BetaNegativeBinomial<false>({x,0},r,a,b).log_mass(0));
}
inline special::LogTails tails(double x,double r,double a,double b) {
  if(x<0) return special::tails_from_log(special::kNegInf,true);
  if(x==special::kPosInf) return special::tails_from_log(special::kNegInf,false);
  x=std::floor(x);
  if(b==1 || r==1) {
    // The upper tail is the gamma ratio B(x+1+s,a)/B(s,a), s the other shape.
    const double upper=-special::count_tails::mixed_log_gamma(b==1?r:b,x+1,a);
    return special::tails_from_log(upper,false);
  }
  typedef special::count_tails::BetaNegativeBinomial<true> Below;
  typedef special::count_tails::BetaNegativeBinomial<false> Above;
  // The mass rises up to (rb-a-r-b)/(a+1).
  return special::count_tails::lighter_tails(x<r*(b/(a+1)),
      [&] {return special::count_tails::log_tail(Below({x,0},r,a,b));},
      [&] {return special::count_tails::log_tail(Above(special::compensated_log::sum(x,1),r,a,b));});
}
}
namespace distributions {
inline double dbnbinom(double x,double size,double alpha,double beta,bool log) {
  if(!bnbinom_detail::valid(size,alpha,beta) || std::isnan(x)) return special::kNaN;
  if(x<0 || !std::isfinite(x) || x!=std::floor(x)) return log ? special::kNegInf : 0;
  const double l=bnbinom_detail::log_mass(x,size,alpha,beta);
  return log ? l : std::exp(l);
}
inline double pbnbinom(double q,double size,double alpha,double beta,bool lower_tail,bool log_p) {
  if(!bnbinom_detail::valid(size,alpha,beta) || std::isnan(q)) return special::kNaN;
  if((size==1 || beta==1) && q>=1 && q<100000) {
    const double upper=bnbinom_detail::unit_tail_product(static_cast<int>(std::floor(q))+1,beta==1?size:beta,alpha);
    if(upper>0 && upper<=.5) return special::small_tail_probability(upper,false,lower_tail,log_p);
  }
  return special::tail_probability(bnbinom_detail::tails(q,size,alpha,beta),lower_tail,log_p);
}
inline double qbnbinom(double p,double size,double alpha,double beta,bool lower_tail,bool log_p) {
  if(!bnbinom_detail::valid(size,alpha,beta) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  if(p==(log_p ? special::kNegInf : 0)) return lower_tail ? 0 : special::kPosInf;
  if(p==(log_p ? 0 : 1)) return lower_tail ? special::kPosInf : 0;
  const double found=special::count_tails::newton_quantile(0,special::kPosInf,size*(beta/(alpha+1)),p,
    lower_tail,log_p,true,true,
    [&](double x) {return bnbinom_detail::tails(x,size,alpha,beta);},
    [&](double x) {return bnbinom_detail::log_mass(x,size,alpha,beta);},
    [&](double x,const special::LogTails &) {return pbnbinom(x,size,alpha,beta,lower_tail,log_p);});
  return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pbnbinom(x,size,alpha,beta,lower_tail,log_p);});
}
template <typename Rng>
inline double rbnbinom(Rng &rng, double size, double alpha, double beta) {
  return rng.rpois(rng.rgamma(size,1)*rng.rgamma(beta,1)/rng.rgamma(alpha,1));
}
}
}
