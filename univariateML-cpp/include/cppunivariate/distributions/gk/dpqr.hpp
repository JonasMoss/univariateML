#pragma once
#include "transform.hpp"

namespace cppunivariate { namespace distributions {

inline double dgk(double x,double mu,double sigma,double g,double k,bool log) {
  return g_transform::density<false>(x,mu,sigma,g,k,log);
}
inline double pgk(double q,double mu,double sigma,double g,double k,bool lower_tail,bool log_p) {
  return g_transform::probability<false>(q,mu,sigma,g,k,lower_tail,log_p);
}
inline double qgk(double p,double mu,double sigma,double g,double k,bool lower_tail,bool log_p) {
  return g_transform::quantile<false>(p,mu,sigma,g,k,lower_tail,log_p);
}
template<typename Rng>
inline double rgk(Rng& rng,double mu,double sigma,double g,double k) {
  if (!g_transform::valid(mu,sigma,g,k)) return special::kNaN;
  if (g==0 && k==0) return rnorm(rng,mu,sigma);
  return g_transform::forward<false>(rng.rnorm(),mu,sigma,g,k);
}

} } // namespace cppunivariate::distributions
