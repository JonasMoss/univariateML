#pragma once
#include "../../core/libm.hpp"
#include "../ht/dpqr.hpp"
namespace cppunivariate {
namespace distributions {
inline double dhcauchy(double x,double mu,double sigma,bool log) { return dht(x,mu,1,sigma,log); }
inline double phcauchy(double q,double mu,double sigma,bool lower_tail,bool log_p) { return pht(q,mu,1,sigma,lower_tail,log_p); }
inline double qhcauchy(double p,double mu,double sigma,bool lower_tail,bool log_p) {
  if(!(sigma>0 && std::isfinite(sigma) && std::isfinite(mu))) return special::kNaN;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if(!tails.valid) return special::kNaN;
  const double offset=special::probability_offset(p,log_p)*(lower_tail?1:-1);
  if(std::abs(offset)<=.25) {
    const double u=std::tan(1.57079632679489661923*offset);
    const double center=mu+sigma;
    return libm::fma(sigma,2*u/(1-u),center)+special::addition_residual(mu,sigma,center);
  }
  if(tails.lower==special::kNegInf) return mu;
  if(tails.upper==special::kNegInf) return special::kPosInf;
  // x = mu+sigma*tan(pi*F/2), or cot(pi*S/2) from the smaller tail.
  const bool small=offset<0;
  const special::two_word::Number half_pi{1.5707963267948966,6.123233995736766e-17};
  if((small?tails.lower:tails.upper)< -80) {
    const auto l=special::two_word::add(special::two_word::log_probability(p,small!=lower_tail,log_p),special::two_word::log(half_pi));
    return special::two_word::shifted_power(mu,sigma,small?l:special::two_word::negative(l),1);
  }
  const auto angle=special::two_word::multiply(half_pi,special::two_word::probability(p,small!=lower_tail,log_p));
  const double t=std::tan(angle.high), low=angle.low*(1+t*t);
  const special::two_word::Number tangent{t,low};
  return special::two_word::affine(mu,sigma,small?tangent:special::two_word::divide({1,0},tangent));
}
template <typename Rng>
inline double rhcauchy(Rng &rng,double mu,double sigma) { return rht(rng,mu,1,sigma); }
} // namespace distributions
} // namespace cppunivariate
