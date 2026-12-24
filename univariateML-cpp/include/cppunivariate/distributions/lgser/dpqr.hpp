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

inline double plgser(double q,double theta,bool lower_tail,bool log_p) {
  if (!(theta>=0 && theta<1)) return special::kNaN;
  if(std::isnan(q)) return special::kNaN;
  if(theta==0 || q<1 || !std::isfinite(q)) return zero_detail::cdf(4,q,theta,0,0,lower_tail,log_p);
  return lgser_detail::tail(std::floor(q),lgser_detail::law(theta)).probability(lower_tail,log_p);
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
  const double draw = rng.runif(0.0, 1.0);
  constexpr int recurrence_limit = 1000000;
  // Near one most draws lie beyond the recurrence. Its rounding stays below
  // 1e-9, so only draws that are surely beyond it skip it.
  const bool beyond = theta>.99999 && draw>plgser(recurrence_limit,theta,true,false)+1e-9;
  if (!beyond) {
    double u = draw;
    double pk = theta / -std::log1p(-theta);
    double k = 1.0;
    for (int count=0;count<recurrence_limit && pk>0;++count) {
      if (!(u>pk)) return k;
      u -= pk;
      pk *= theta * k / (k + 1.0);
      k += 1.0;
    }
  }
  return zero_detail::quantile(4,draw,theta,0,0,true,false,-1,false);
}

} // namespace distributions
} // namespace cppunivariate
