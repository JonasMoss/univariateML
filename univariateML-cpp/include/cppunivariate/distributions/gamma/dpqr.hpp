// Gamma distribution: scalar d/p/q/r.
// Parameters: shape > 0, scale > 0 (README order).
// Support: x >= 0.
//
// Regularized incomplete gamma tails, with logarithmic continuations
// and inversion for a two-word log quantile.

#pragma once

#include "../../core/libm.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include "../../special/gamma_inverse.hpp"

#include <cmath>
#include <limits>

namespace cppunivariate {
namespace distributions {

inline double dgamma(double x, double shape, double scale, bool log) {
  if (!(scale > 0.0 && std::isfinite(scale))) return special::kNaN;
  const double rate = 1.0 / scale;
  const double log_rate = std::isfinite(rate) ? std::log(rate) : -std::log(scale);
  if (!(shape > 0.0 && std::isfinite(shape)) || std::isnan(x)) return special::kNaN;
  if (x < 0.0 || x == special::kPosInf) return log ? special::kNegInf : 0.0;
  if (x == 0.0) {
    if (shape < 1.0) return special::kPosInf;
    if (shape > 1.0) return log ? special::kNegInf : 0.0;
    return log ? log_rate : rate;
  }
  const double ld=special::gamma_log_density_positive(x,shape,scale);
  return log ? ld : std::exp(ld);
}

inline double pgamma(double q, double shape, double scale, bool lower_tail,
                     bool log_p) {
  if (!(scale > 0.0 && std::isfinite(scale))) return special::kNaN;
  if (!(shape>0 && std::isfinite(shape)) || std::isnan(q)) return special::kNaN;
  if(q<=0) return special::tail_probability(special::tails_from_log(special::kNegInf,true),lower_tail,log_p);
  if(q==special::kPosInf) return special::tail_probability(special::tails_from_log(special::kNegInf,false),lower_tail,log_p);
  if(shape==1) {
    // exp(-h) amplifies the rounding of h=q/scale, so carry its residual.
    const double h=q/scale, e=std::exp(-h);
    const double E=e>0 ? libm::fma(-e,libm::fma(-h,scale,q)/scale,e) : e;
    return special::hazard_probability(h,E,special::log_positive_ratio(q,scale),false,lower_tail,log_p);
  }
  special::LogTails tails;
  if(special::gamma_laplace_tails(q,shape,scale,tails))
    return special::tail_probability(tails,lower_tail,log_p);
  if(shape>=16) return special::tail_probability(special::gamma_centered_physical_tails(q,shape,scale),lower_tail,log_p);
  const double x=q/scale;
  const double lx=special::log_positive_ratio(q,scale);
  // A subnormal quotient has lost digits that its logarithm keeps.
  const bool ordinary=std::isfinite(x) && x>=std::numeric_limits<double>::min();
  tails=special::gamma_log_tails(lx,shape,ordinary?x:special::kNaN);
  if(ordinary && tails.valid) {
    const double residual=libm::fma(-x,scale,q)/scale;
    if(residual!=0) {
      const bool lower=tails.lower<=tails.upper;
      const double small=lower?tails.lower:tails.upper;
      if(std::isfinite(small)) {
        const double correction=std::copysign(std::exp(std::log(std::abs(residual))+
            special::gamma_log_density_positive(x,shape,1)-small),residual)*(lower?1:-1);
        // First-order transport has a negligible remainder at this margin.
        if(std::abs(correction)<=1e-7) tails=special::tails_from_log(small+std::log1p(correction),lower);
        // Beyond it x>1e8, and the hazard moves by at most 16/x^2 per unit of x.
        else if(!lower && x>1e6) tails=special::tails_from_log(small+correction,false);
        else return special::kNaN;
      }
    }
  }
  return special::tail_probability(tails,lower_tail,log_p);
}

inline double qgamma(double p, double shape, double scale, bool lower_tail,
                     bool log_p) {
  if (!(scale > 0.0 && std::isfinite(scale))) return special::kNaN;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if(!tails.valid || !(shape>0 && std::isfinite(shape))) return special::kNaN;
  if(shape==1 && -tails.upper>=std::numeric_limits<double>::min()) return -tails.upper*scale;
  const auto target=special::gamma_inverse::target(p,lower_tail,log_p);
  return special::gamma_inverse::scaled_exponential(scale,special::gamma_inverse::log_quantile(target,{shape,0}));
}

template <typename Rng>
inline double rgamma(Rng &rng, double shape, double scale) {
  if (!(scale > 0.0 && std::isfinite(scale))) return special::kNaN;
  if (!(shape > 0.0 && std::isfinite(shape))) return special::kNaN;
  return rng.rgamma(shape, scale);
}

}  // namespace distributions
}  // namespace cppunivariate
