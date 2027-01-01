#pragma once
#include "../../core/libm.hpp"
#include "cppunivariate/core/constants.hpp"
#include "../../special/tails.hpp"
#include "mle.hpp"
#include "../../special/special.hpp"
namespace cppunivariate {
namespace distributions {
// log(epsilon*Z/2) with Z the normalizer huber_z, which itself overflows for
// a tiny epsilon: epsilon*Z/2=exp(-epsilon^2/2)+epsilon*int_0^epsilon exp(-t^2/2).
// One exponential tail holds the share exp(-epsilon^2/2)/(epsilon*Z).
inline double huber_log_mass(double epsilon) {
  const double normal=1.2533141373155002512*std::erf(epsilon*0.70710678118654752440);
  if (epsilon<1) return std::log1p(std::expm1(-0.5*epsilon*epsilon)+epsilon*normal);
  return std::log(epsilon)+std::log(normal+std::exp(-(0.5*epsilon)*epsilon)/epsilon);
}
// The linear loss epsilon*(|x-mu|/sigma-epsilon/2) for |x-mu|/sigma=a>=epsilon.
inline double huber_linear_loss(double x, double mu, double sigma, double epsilon, double a) {
  if (std::isfinite(a)) return epsilon*(a-epsilon/2);
  const double linear=std::abs(special::support_offset(x,mu,sigma,epsilon));
  return std::isfinite(linear) ? linear-(0.5*epsilon)*epsilon : linear;
}
inline double dhuber(double x, double mu, double sigma, double epsilon, bool log) {
  if (!(sigma>0 && epsilon>0) || !std::isfinite(mu) ||
      !std::isfinite(sigma) || !std::isfinite(epsilon))
    return std::numeric_limits<double>::quiet_NaN();
  if (!std::isfinite(x)) return std::isnan(x) ? x : (log ? special::kNegInf : 0);
  const double a=std::abs(special::scaled_difference(x,mu,sigma));
  const double l=std::log(epsilon)-std::log(sigma)-0.69314718055994530942-huber_log_mass(epsilon)
      -(a<=epsilon ? (0.5*a)*a : huber_linear_loss(x,mu,sigma,epsilon,a));
  return log ? l : std::exp(l);
}
inline double phuber(double q, double mu, double sigma, double epsilon,
                     bool lower_tail, bool log_p) {
  if (!(sigma>0 && epsilon>0 && std::isfinite(mu) && std::isfinite(sigma) && std::isfinite(epsilon))) return special::kNaN;
  const double z=special::scaled_difference(q,mu,sigma), a=std::fabs(z), log_mass=huber_log_mass(epsilon);
  double lp;
  if(std::isinf(q)) lp=special::kNegInf;
  else if(a>=epsilon) lp=-huber_linear_loss(q,mu,sigma,epsilon,a)-0.69314718055994530942-log_mass;
  else {
    const double normal=0.91893853320467274178+special::normal_log_upper(a);
    const double edge_normal=0.91893853320467274178+special::normal_log_upper(epsilon);
    const double log_epsilon=std::log(epsilon), exponential=-(.5*epsilon)*epsilon;
    lp=special::log_sum_exp(log_epsilon+special::log_diff_exp(normal,edge_normal),exponential)
        -0.69314718055994530942-log_mass;
  }
  return special::tail_probability(special::tails_from_log(lp,z<=0),lower_tail,log_p);
}
inline double qhuber(double p, double mu, double sigma, double epsilon,
                     bool lower_tail, bool log_p) {
  if (!(sigma>0 && epsilon>0 && std::isfinite(mu) && std::isfinite(sigma) && std::isfinite(epsilon))) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  const double offset=special::probability_minus_half(p,lower_tail,log_p);
  const double central=offset*huber_z(epsilon);
  if (std::fabs(central)<1e-3 && std::fabs(central)<epsilon/2)
    return libm::fma(sigma,central+central*central*central/6,mu);

  const double lp=std::min(t.lower,t.upper), sign=t.lower<t.upper ? -1.0 : 1.0;
  if (offset==0) return mu;
  if (lp==special::kNegInf) return sign*special::kPosInf;
  // log(2*tail), from the offset near the median, against the mass log.
  const double level=(std::fabs(offset)<0.25 ? std::log1p(-2*std::fabs(offset))
      : lp+0.69314718055994530942)+huber_log_mass(epsilon);
  if (level>-(0.5*epsilon)*epsilon) return libm::fma(sigma,sign*special::fs_log_quantile(lp,
      [epsilon](double z) { return phuber(z,0,1,epsilon,false,true); }),mu);
  const double a=epsilon/2-level/epsilon;
  if (std::isfinite(a)) return libm::fma(sigma,sign*a,mu);
  // The scale can still rescue a quotient by a tiny epsilon.
  const double distance=special::support_offset(sigma,0,epsilon,-level);
  return std::isfinite(distance) ? mu+sign*distance
      : 4*(mu/4+sign*special::support_offset(sigma,0,epsilon,-level/4));
}
// Preserve the existing seeded sampler transform independently of the
// tail-accurate public quantile. No RNG draws or arithmetic are changed.
inline double huber_sampling_quantile(double p, double mu, double sigma, double epsilon,
                     bool lower_tail, bool log_p) {
  if (log_p) p=std::exp(p);
  if (!lower_tail) p=1-p;
  if (!(p>=0 && p<=1 && sigma>0 && epsilon>0) ||
      !std::isfinite(mu) || !std::isfinite(sigma) || !std::isfinite(epsilon))
    return std::numeric_limits<double>::quiet_NaN();
  const double t=std::min(p,1-p), norm=huber_z(epsilon);
  const double edge=std::exp(-epsilon*epsilon/2)/epsilon/norm;
  double a;
  if (t<=edge) a=epsilon/2-(std::log(t)+std::log(epsilon)+std::log(norm))/epsilon;
  else a=cppunivariate::special::qnorm(0.5+(0.5-t)*norm/std::sqrt(2*std::acos(-1.0)),0,1,true,false);
  return mu+sigma*(p<0.5 ? -a : a);
}
template <typename Rng>
inline double rhuber(Rng& rng, double mu, double sigma, double epsilon) {
  return huber_sampling_quantile(rng.runif(0,1),mu,sigma,epsilon,true,false);
}
}
}
