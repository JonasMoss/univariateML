// Logarithmic-series distribution (extraDistr).
// Fitted parameter: 0 < theta < 1. Evaluation includes the theta = 0 limit.
//   p(k) = (-1/log(1-theta)) * theta^k / k
//   F(k) = sum_{j=1}^{k} p(j)
// Sampler: inverse-CDF via Kemp-style iterative search; matches extraDistr's
// rng_lgser exactly so set.seed bit-equivalence holds.

#pragma once
#include "../../special/tails.hpp"

#include "../pois/ztpois_dpqr_core.hpp"
#include <cmath>

namespace cppunivariate {
namespace distributions {



inline double dlgser(double x,double theta,bool log) {
  return zero_detail::density(4,x,theta,0,0,log);
}

}
namespace lgser_detail {
// sum_{j>=k} theta^(j-k)/j, for k>=1 and 0<theta<1. Each term is at most
// theta times the last, which bounds the rest of the series. NaN if no route closes.
inline double scaled_upper(double k,double theta) {
  if(theta<=.95) {
    // At such counts the denominators are equal to binary64 precision.
    if(k>1e20) return 1/k/(1-theta);
    double power=1,total=0,low=0;
    for(int i=0;i<2000;++i) {
      // A fresh power now and then stops the products from drifting.
      if(i%16==0) power=std::pow(theta,static_cast<double>(i));
      const double term=power/(k+i),next=total+term;
      low+=special::addition_residual(total,term,next);
      total=next;power*=theta;
      if(term*theta<=total*1e-17*(1-theta)) return total+low;
    }
    return special::kNaN;
  }
  const double t=-std::log(theta), x=k*t;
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
  const double c6=(std::pow(t,5)+5*std::pow(t,4)*u+20*std::pow(t,3)*u*u+
    60*t*t*std::pow(u,3)+120*t*std::pow(u,4)+120*std::pow(u,5))*u/30240;
  const double bound=std::pow(t+7*u,7)*u/1209600;
  const double total=e1+(.5*u+c2+c4+c6);
  return bound>total*1e-12 ? special::kNaN : total;
}
}
namespace distributions {

inline double plgser(double q,double theta,bool lower_tail,bool log_p) {
  if (!(theta>=0 && theta<1)) return special::kNaN;
  if(std::isnan(q)) return special::kNaN;
  if(theta==0 || q<1 || !std::isfinite(q)) return zero_detail::cdf(4,q,theta,0,0,lower_tail,log_p);
  const double k=std::floor(q)+1, normalizer=-std::log1p(-theta);
  if(k<200) {
    const int n=static_cast<int>(k)-1;
    double sum=0, correction=0, power=theta;
    for(int j=1;j<=n;++j) {
      if(j%16==0) power=std::pow(theta,static_cast<double>(j));
      const double y=power/j-correction, next=sum+y;
      correction=(next-sum)-y;sum=next;power*=theta;
    }
    if(sum<=.5*normalizer) return special::small_tail_probability(sum/normalizer,true,lower_tail,log_p);
    // Add the masses up to 199 to a tail that starts far enough out for
    // the asymptotic route; smaller theta sums its own short series.
    if(theta>.95) {
      double upper=std::pow(theta,200.0)*lgser_detail::scaled_upper(200,theta);
      for(int j=199;j>n;--j) upper+=std::pow(theta,static_cast<double>(j))/j;
      return std::isnan(upper) ? upper :
        special::small_tail_probability(upper/normalizer,false,lower_tail,log_p);
    }
  }
  const double scaled=lgser_detail::scaled_upper(k,theta);
  if(std::isnan(scaled)) return scaled;
  const double upper=std::pow(theta,k)*(scaled/normalizer);
  if(std::isnormal(upper)) return special::small_tail_probability(upper,false,lower_tail,log_p);
  const double lp=k*std::log(theta)+std::log(scaled)-std::log(normalizer);
  return special::tail_probability(special::tails_from_log(lp,false),lower_tail,log_p);
}

inline double qlgser(double p,double theta,bool lower_tail,bool log_p) {
  if (!(theta>=0 && theta<1) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  if(theta==0) return 1;
  if(p==(log_p ? special::kNegInf : 0)) return lower_tail ? 1 : special::kPosInf;
  if(p==(log_p ? 0 : 1)) return lower_tail ? special::kPosInf : 1;
  const double found=special::discrete_search(1,special::kPosInf,[&](double x) {
    return special::discrete_reached(plgser(x,theta,lower_tail,log_p),p,lower_tail,log_p);
  });
  return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return plgser(x,theta,lower_tail,log_p);});
}

template <typename Rng>
inline double rlgser(Rng &rng, double theta) {
  // Single runif call per sample; preserve the recurrence on ordinary inputs.
  if (!(theta>=0 && theta<1)) return special::kNaN;
  if (theta==0) return 1;
  double u = rng.runif(0.0, 1.0);
  double pk = -theta / std::log(1.0 - theta);
  double k = 1.0;
  int count=0;
  for (;u>pk && count<1000000;++count) {
    if (!(pk>0) || !std::isfinite(pk) || k+1==k) return special::kNaN;
    u -= pk;
    pk *= theta * k / (k + 1.0);
    k += 1.0;
  }
  return count==1000000 || std::isnan(u) ? special::kNaN : k;
}

} // namespace distributions
} // namespace cppunivariate
