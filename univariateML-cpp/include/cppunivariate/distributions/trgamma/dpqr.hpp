// Transformed gamma d/p/q/r, actuar parameterisation:
//   f(x) = shape2 * u^shape1 * exp(-u) / (x * Gamma(shape1)), u = (x/scale)^shape2.
// Quantiles and draws are formed on the log scale, so scale * G^(1/shape2)
// does not overflow when G^(1/shape2) alone would.
#pragma once
#include "../../core/libm.hpp"
#include "../gamma/dpqr.hpp"
#include "../../special/fixed_log.hpp"
#include "../../special/gamma_inverse.hpp"
#include "../../special/three_word.hpp"

#include "mle.hpp"

#include <cmath>
#include <limits>

namespace cppunivariate {
namespace distributions {

inline bool trgamma_valid(double shape1, double shape2, double scale) {
  return shape1 > 0.0 && shape2 > 0.0 && scale > 0.0 && std::isfinite(shape1) &&
         std::isfinite(shape2) && std::isfinite(scale);
}

// Shared unit-gamma helpers retain logarithmic arguments below underflow.
inline double trgamma_gamma_logcdf(double logu, double a) {
  return special::gamma_log_tails(logu,a).lower;
}

constexpr double trgamma_centered_shape_threshold = 1e5;

// Use the original operands to retain the offset from log(shape1).
inline double trgamma_centered_log_argument(double num, double den, double a,
                                            double c, double lu) {
  // log(a) is at most 710. Beyond this cut the subtraction is well
  // conditioned, and no wide product of a possibly huge power is needed.
  if (std::abs(lu)>2048) return lu-std::log(a);
  namespace wide = special::three_word;
  int en=0, ed=0;
  const double mn=std::frexp(num,&en), md=std::frexp(den,&ed);
  wide::Number ratio;
  if (std::abs(en-ed)<=1 && num>den*.5 && num*.5<den) {
    // The subtraction is exact by Sterbenz, including subnormal operands.
    const double difference=std::scalbn(mn,en-ed)-md;
    ratio=wide::log1p(wide::divide({difference},{md}));
  } else {
    ratio=wide::add(wide::logarithm({mn}),wide::negative(wide::logarithm({md})));
    ratio=wide::add(ratio,wide::multiply({double(en-ed)},wide::log_two()));
  }
  const auto z=wide::add(wide::multiply({c},ratio),wide::negative(wide::logarithm({a})));
  if (a>=1e40 && std::abs(z.high)<1e-25)
    return special::fixed_log::centered(num,den,a,c);
  return z.high;
}

// Integrating exp(-u) between exp(-u) and one bounds the leading
// small-Gamma CDF's relative error by u. Preserve a*c when c*log(x/s)
// overflows, and require this remainder to resolve the smaller tail.
inline special::LogTails trgamma_power_tails(double num,double den,double a,double c) {
  const double lr=special::log_positive_ratio(num,den), lu=c*lr;
  if (a>=trgamma_centered_shape_threshold && std::isfinite(lu)) {
    const double z=trgamma_centered_log_argument(num,den,a,c,lu), root=std::sqrt(a);
    return special::tails_from_log(special::gamma_centered::log_tail(root*z,1/root),z<0);
  }
  if(a<1 && std::isfinite(lr)) {
    const double normalizer=special::lgamma1p(a);
    const double lp=std::isfinite(lu)?libm::fma(a,lu,-normalizer):(a*c)*lr-normalizer;
    if(lp<0 && lu<std::log(1e-12)+std::min(0.0,std::log(-lp)))
      return special::tails_from_log(lp,true);
  }
  return special::gamma_log_tails(lu,a);
}
// scale*G^(1/c), or scale*G^(-1/c) for the inverse family.
inline double trgamma_power_quantile(double p,double a,double c,double scale,
                                     bool lower,bool log_p,bool inverse) {
  const auto target=special::gamma_inverse::target(p,lower,log_p);
  const auto lg=special::gamma_inverse::log_quantile(target,{a,0},1/c);
  special::compensated_log::Number v=special::compensated_log::divide(lg,{c,0});
  if (lg.high==special::kNegInf && std::isfinite(target.lower.high)) {
    // log G lies below -DBL_MAX, but its power need not. Both the series
    // remainder exp(log G) and log Gamma(1+a)/a are then negligible.
    const auto product=special::compensated_log::multiply({a,0},{c,0});
    if (std::isnormal(product.high)) v=special::compensated_log::divide(target.lower,product);
  }
  return special::gamma_inverse::scaled_exponential(scale,inverse?special::compensated_log::negative(v):v);
}

inline double trgamma_power_logdensity(double x,double num,double den,double a,double c) {
  const double lr=special::log_positive_ratio(num,den), lu=c*lr;
  if(a<1) {
    if(lu==special::kPosInf) return special::kNegInf;
    const double product=a*c;
    const double logproduct=product>0?std::log(product):std::log(a)+std::log(c);
    const double power=std::isfinite(lu)?a*lu:product*lr;
    return logproduct-std::log(x)+power-std::exp(lu)-special::lgamma1p(a);
  }
  if (!std::isfinite(lu)) return special::kNegInf;
  const double z=a>=trgamma_centered_shape_threshold ? trgamma_centered_log_argument(num,den,a,c,lu) : lu-std::log(a);
  const double penalty=std::abs(z)<0.1 && a>=trgamma_centered_shape_threshold
      ? special::gamma_centered::penalty(std::sqrt(a)*z,1/std::sqrt(a))
      : a*trgamma_detail::expm1_minus(z);
  return std::log(c)+.5*std::log(a)-trgamma_detail::kHalfLog2Pi
      -trgamma_detail::stirling_remainder(a)-penalty-std::log(x);
}

inline double dtrgamma(double x, double shape1, double shape2, double scale, bool log) {
  if (!trgamma_valid(shape1, shape2, scale)) return std::numeric_limits<double>::quiet_NaN();
  if (std::isnan(x)) return x;
  if (!(x >= 0.0) || !std::isfinite(x)) return log ? -std::numeric_limits<double>::infinity() : 0.0;
  if (x == 0.0) {
    const double difference = libm::fma(shape1,shape2,-1.0);
    if (difference < 0.0) return std::numeric_limits<double>::infinity();
    if (difference > 0.0) return log ? -std::numeric_limits<double>::infinity() : 0.0;
    const double ld = std::log(shape2) - std::log(scale) - libm::lgamma(shape1);
    return log ? ld : std::exp(ld);
  }
  const double ld=trgamma_power_logdensity(x,x,scale,shape1,shape2);
  return log ? ld : std::exp(ld);
}

inline double ptrgamma(double q, double shape1, double shape2, double scale, bool lower_tail,
                       bool log_p) {
  if (!trgamma_valid(shape1,shape2,scale) || std::isnan(q)) return special::kNaN;
  if (shape2==1) return pgamma(q,shape1,scale,lower_tail,log_p);
  const auto tails=q<=0?special::tails_from_log(special::kNegInf,true):
    trgamma_power_tails(q,scale,shape1,shape2);
  return special::tail_probability(tails,lower_tail,log_p);
}

inline double qtrgamma(double p, double shape1, double shape2, double scale, bool lower_tail,
                       bool log_p) {
  if (!trgamma_valid(shape1, shape2, scale)) return std::numeric_limits<double>::quiet_NaN();
  return trgamma_power_quantile(p,shape1,shape2,scale,lower_tail,log_p,false);
}

template <typename Rng>
inline double rtrgamma(Rng &rng, double shape1, double shape2, double scale) {
  if (!trgamma_valid(shape1, shape2, scale)) return std::numeric_limits<double>::quiet_NaN();
  if (shape1 < 0.01) return qtrgamma(rng.runif(0.0, 1.0), shape1, shape2, scale, true, false);
  return std::exp(std::log(scale) + std::log(rng.rgamma(shape1, 1.0)) / shape2);
}

}  // namespace distributions
}  // namespace cppunivariate
