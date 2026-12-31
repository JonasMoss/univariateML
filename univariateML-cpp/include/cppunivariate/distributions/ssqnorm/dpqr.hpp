// X = mu + sigma Z |Z| for a standard normal Z.
#pragma once
#include "../norm/dpqr.hpp"

namespace cppunivariate {
namespace ssqnorm_detail {
inline bool valid(double mu, double sigma) {
  return std::isfinite(mu) && sigma > 0 && std::isfinite(sigma);
}

// Keep both |x-mu| and |x-mu|/(2*sigma) in range where possible.
// The half-distance can be finite even if subtraction overflows.
struct Distance {
  double value;
  bool halved;
  Distance(double x, double mu) : value(std::abs(x-mu)), halved(std::isinf(value)) {
    if (halved) value = std::abs(.5*x - .5*mu);
  }
  double half_ratio(double sigma) const {
    const double r = value/sigma;
    if (halved) return r;
    return std::isinf(r) ? (.5*value)/sigma : .5*r;
  }
  double logarithm() const {
    return std::log(value) + (halved ? .69314718055994530942 : 0);
  }
};

inline double transform(double mu, double sigma, special::two_word::Number z) {
  namespace tw = special::two_word;
  const auto square = tw::multiply(z,z);
  return tw::affine(mu,sigma,z.high < 0 ? tw::negative(square) : square);
}
}  // namespace ssqnorm_detail

namespace distributions {
inline double dssqnorm(double x, double mu, double sigma, bool log) {
  if (!ssqnorm_detail::valid(mu,sigma) || std::isnan(x)) return special::kNaN;
  if (x == mu) return special::kPosInf;
  const ssqnorm_detail::Distance d(x,mu);
  const double ld = -1.6120857137646180512 - .5*(std::log(sigma)+d.logarithm())
                    - d.half_ratio(sigma);
  return log ? ld : std::exp(ld);
}

inline double pssqnorm(double q, double mu, double sigma, bool lower_tail, bool log_p) {
  if (!ssqnorm_detail::valid(mu,sigma) || std::isnan(q)) return special::kNaN;
  const ssqnorm_detail::Distance d(q,mu);
  const double half = d.half_ratio(sigma);
  // At this scale the log Mills correction is below one rounding unit.
  if (half > 1e18)
    return special::tail_probability(special::tails_from_log(-half,q < mu),lower_tail,log_p);
  const double z = std::copysign(std::sqrt(2*half),q-mu);
  return pnorm(z,0,1,lower_tail,log_p);
}

inline double qssqnorm(double p, double mu, double sigma, bool lower_tail, bool log_p) {
  if (!ssqnorm_detail::valid(mu,sigma)) return special::kNaN;
  if (std::isnan(p) || (log_p ? p >= 0 || p == special::kNegInf : p <= 0 || p >= 1))
    return special::normal_quantile(p,lower_tail,log_p);
  namespace tw = special::two_word;
  if (log_p && p < -1e40) {
    // z² = -2p - log(-4*pi*p) + O(log(-p)/p). Keep the correction
    // for cancellation against mu, and the factor of two as an exponent.
    const tw::Number half{-p, -.5*(std::log(-p)+2.531024246969290793)};
    return tw::affine(mu,sigma,lower_tail ? tw::negative(half) : half,1);
  }
  return ssqnorm_detail::transform(mu,sigma,tw::normal_quantile(p,lower_tail,log_p));
}

template <typename Rng>
inline double rssqnorm(Rng &rng, double mu, double sigma) {
  if (!ssqnorm_detail::valid(mu,sigma)) return special::kNaN;
  return ssqnorm_detail::transform(mu,sigma,{rng.rnorm(),0});
}
}  // namespace distributions
}  // namespace cppunivariate
