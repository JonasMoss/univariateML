// Uniform distribution on [min, max].
//   f(x)    = 1/(max-min)              for x in [min, max]
//   F(x)    = (x - min)/(max - min)    for x in [min, max]
//   F^-1(p) = min + p * (max - min)
// R semantics: density at endpoints is 1/(max-min) (closed interval).

#pragma once

#include "../../core/libm.hpp"
#include "../../special/tails.hpp"

#include <cmath>

namespace cppunivariate {
namespace distributions {

inline double unif_log_distance(double hi,double lo) {
  const double d=hi-lo;
  return std::isfinite(d) ? std::log(d) : std::log(hi/2-lo/2)+std::log(2.0);
}
// (hi-lo)/width with the rounding of both subtractions restored.
inline double unif_fraction(double hi,double lo,double max,double min) {
  const double d=hi-lo, w=max-min;
  const double dv=hi-d, dl=(hi-(d+dv))+(dv-lo), wv=max-w, wl=(max-(w+wv))+(wv-min);
  const double r=d/w;
  return r+r*(dl/d-wl/w);
}
inline double dunif(double x, double min, double max, bool log) {
  if (!(std::isfinite(min) && std::isfinite(max) && max>min)) return special::kNaN;
  if (std::isnan(x)) return special::kNaN;
  const double ld=(x<min || x>max) ? special::kNegInf : -unif_log_distance(max,min);
  return log ? ld : std::exp(ld);
}

inline double punif(double q, double min, double max, bool lower_tail,
                    bool log_p) {
  if (!(std::isfinite(min) && std::isfinite(max) && max>min)) return special::kNaN;
  if (std::isnan(q)) return special::kNaN;
  if (q<=min) return special::tail_probability(special::tails_from_log(special::kNegInf,true),lower_tail,log_p);
  if (q>=max) return special::tail_probability(special::tails_from_log(special::kNegInf,false),lower_tail,log_p);
  const bool small_lower=q-min<=max-q;
  if (std::isfinite(max-min)) {
    const double r=small_lower ? unif_fraction(q,min,max,min) : unif_fraction(max,q,max,min);
    if (std::isnormal(r)) {
      if (small_lower==lower_tail) return log_p ? std::log(r) : r;
      return log_p ? std::log1p(-r) : 1-r;
    }
  }
  const double ld=unif_log_distance(max,min);
  if (small_lower!=lower_tail) {
    const double r=std::exp((small_lower ? unif_log_distance(q,min) : unif_log_distance(max,q))-ld);
    return log_p ? std::log1p(-r) : 1-r;
  }
  return special::tail_probability({unif_log_distance(q,min)-ld,unif_log_distance(max,q)-ld,true},lower_tail,log_p);
}

inline double qunif(double p, double min, double max, bool lower_tail,
                    bool log_p) {
  if (!(std::isfinite(min) && std::isfinite(max) && max>min)) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  const double offset=special::probability_minus_half(p,lower_tail,log_p);
  if (std::abs(offset)<=0.25) return special::centered_interval_quantile(min,max,offset);
  if (!std::isfinite(max-min))
    return min*std::exp(t.upper)+max*std::exp(t.lower);
  const bool small_lower=t.lower<t.upper;
  const double s=special::smaller_probability(p,small_lower,lower_tail,log_p);
  if (std::isnormal(s))
    return small_lower ? libm::fma(s,max-min,min) : libm::fma(-s,max-min,max);
  const double lw=unif_log_distance(max,min);
  return small_lower ? min+std::exp(t.lower+lw) : max-std::exp(t.upper+lw);
}

template <typename Rng>
inline double runif(Rng &rng, double min, double max) {
  return rng.runif(min, max);
}

}  // namespace distributions
}  // namespace cppunivariate
