// Direct Euler--Maclaurin tails; no support enumeration or integer narrowing.
#pragma once
#include "../../core/libm.hpp"
#include "mle.hpp"
#include "zipf_dpqr.hpp"
namespace cppunivariate {
namespace zeta_detail {
inline bool valid(double s) { return std::isfinite(s) && s>1; }
// zeta(s) without a logarithm; the finite sum is complete for s>32.
inline double normalizer(double s) {
  if (s<=32) return special::zeta(s);
  double sum=0;
  for (int k=2;k<=1024;++k) {
    const double term=libm::pow(static_cast<double>(k),-s);
    sum+=term;
    if (!(term>sum*1e-20)) break;
  }
  return 1+sum;
}
// Euler--Maclaurin corrections B2..B12 for the sum of j^-s from j=a, divided
// by a^-s. Callers keep s/a small enough for the terms to fall quickly.
inline double corrections(double a,double s) {
  const double v=1/a;
  double term=s*v, total=term/12;
  constexpr double c[]={-1.0/720,1.0/30240,-1.0/1209600,1.0/47900160,-691.0/1307674368000};
  for (int j=0;j<5;++j) {
    term*=((s+2*j+1)*v)*((s+2*j+2)*v);
    total+=term*c[j];
  }
  return total;
}
// Sum of j^-s over j>=a as a^(-power)*sum. s-1 is exact in binary64.
struct Tail { double power,sum; };
inline Tail upper_sum(double a,double s) {
  if (a>=64 && s/a<.05) return {s-1,1/(s-1)+(.5+corrections(a,s))/a};
  // Add terms scaled by a^-s until the expansion applies. After 1024 terms
  // with s/b still above .05 the remainder is below 1e-20 of the sum.
  double sum=0,low=0;
  for (int j=0;j<1024;++j) {
    const double b=a+j, ratio=special::ratio_power(a,b,s);
    const bool closed=b>=64 && s/b<.05;
    const double term=closed ? ratio*(b/(s-1)+.5+corrections(b,s)) : ratio;
    const double next=sum+term;
    low+=special::addition_residual(sum,term,next);
    sum=next;
    // Terms decrease, and at most 1024 of them precede a remainder of
    // at most twenty terms' size.
    if (closed || term*2048<sum*1e-17) break;
  }
  return {s,sum+low};
}
// Sum of j^-s for j<=k. Used where the upper tail exceeds one half, so any
// k>64 comes with a small s and the same expansion holds at both ends of 65..k.
inline double lower_sum(double k,double s) {
  double sum=0;
  if (k>64) {
    const double v=s-1, first=libm::pow(65.0,-s), last=libm::pow(k,-s);
    sum=first*(-65*std::expm1(-v*std::log(k/65))/v+.5+corrections(65,s))+last*(.5-corrections(k,s));
  }
  for (int j=static_cast<int>(std::min(k,64.0));j>=1;--j) sum+=libm::pow(static_cast<double>(j),-s);
  return sum;
}
}
namespace distributions {
inline double dzeta(double x,double s,bool log=false) {
  if (!zeta_detail::valid(s) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x) || x<1 || x!=std::floor(x)) return log ? special::kNegInf : 0;
  const double lp=-s*std::log(x)-zeta_detail::logz(s);
  return log ? lp : std::exp(lp);
}
inline double pzeta(double q,double s,bool lower_tail=true,bool log_p=false) {
  if (!zeta_detail::valid(s) || std::isnan(q)) return special::kNaN;
  if (q<1) return lower_tail ? (log_p ? special::kNegInf : 0) : (log_p ? 0 : 1);
  if (!std::isfinite(q)) return lower_tail ? (log_p ? 0 : 1) : (log_p ? special::kNegInf : 0);
  const double k=std::floor(q), z=zeta_detail::normalizer(s);
  const auto above=zeta_detail::upper_sum(k+1,s);
  // Stay on the natural scale down to its last normal value.
  const double upper=libm::pow(k+1,-above.power)*(above.sum/z);
  if (upper>.5) return special::small_tail_probability(std::min(1.0,zeta_detail::lower_sum(k,s)/z),true,lower_tail,log_p);
  if (std::isnormal(upper)) return special::small_tail_probability(upper,false,lower_tail,log_p);
  const double lp=std::log(above.sum)-above.power*std::log(k+1)-std::log(z);
  return special::tail_probability(special::tails_from_log(lp,false),lower_tail,log_p);
}
inline double zeta_quantile(double p,double s,bool lower_tail,bool log_p,bool fuzz) {
  if (!zeta_detail::valid(s) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  if (p==(log_p ? special::kNegInf : 0)) return lower_tail ? 1 : special::kPosInf;
  if (p==(log_p ? 0 : 1)) return lower_tail ? special::kPosInf : 1;
  const double found=special::discrete_search(1,special::kPosInf,[&](double k) {
    const double f=pzeta(k,s,lower_tail,log_p);
    return special::discrete_reached(f,p,lower_tail,log_p,fuzz);
  });
  if(!fuzz) return found;
  return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pzeta(x,s,lower_tail,log_p);});
}
inline double qzeta(double p,double s,bool lower_tail=true,bool log_p=false) {
  return zeta_quantile(p,s,lower_tail,log_p,true);
}
template <typename Rng> inline double rzeta(Rng &rng,double s) { return zeta_quantile(rng.runif(0,1),s,true,false,false); }
}
}
