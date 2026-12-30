#pragma once
#include "../gk/transform.hpp"

namespace cppunivariate { namespace distributions {

inline double dgandh(double x,double mu,double sigma,double g,double h,bool log) {
  return g_transform::density<true>(x,mu,sigma,g,h,log);
}
inline double pgandh(double q,double mu,double sigma,double g,double h,bool lower_tail,bool log_p) {
  return g_transform::probability<true>(q,mu,sigma,g,h,lower_tail,log_p);
}
inline double qgandh(double p,double mu,double sigma,double g,double h,bool lower_tail,bool log_p) {
  return g_transform::quantile<true>(p,mu,sigma,g,h,lower_tail,log_p);
}
template<typename Rng>
inline double rgandh(Rng& rng,double mu,double sigma,double g,double h) {
  if (!g_transform::valid(mu,sigma,g,h)) return special::kNaN;
  if (g==0 && h==0) return rnorm(rng,mu,sigma);
  return g_transform::forward<true>(rng.rnorm(),mu,sigma,g,h);
}

} } // namespace cppunivariate::distributions
