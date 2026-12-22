// Hypergeometric distribution: scalar d/p/q/r in m (population successes),
// N (total population), k (draws), all whole, with m <= N and k <= N.
// Support max(0, k - (N - m)) <= x <= min(k, m).
// Public arguments follow README (m, N, k); failures n = N - m.

#pragma once
#include "../../special/count_tails.hpp"
#include "../../special/tails.hpp"

#include "mle.hpp"

#include <algorithm>
#include <cfloat>
#include <cmath>
#include <limits>

namespace cppunivariate {
namespace distributions {

namespace hyper_dpqr_detail {

inline bool valid(double N, double m, double k) {
  return hyper_detail::is_count(N) && hyper_detail::is_count(m) &&
         hyper_detail::is_count(k) && m <= N && k <= N;
}

// Both tails for whole N, m, k. The lower one is the upper tail of the
// k - X unmarked draws. See special/count_tails.hpp.
inline special::LogTails tails(double q, double N, double m, double k) {
  typedef special::count_tails::Hyper Law;
  const double lo = std::max(0.0, k - (N - m)), hi = std::min(k, m);
  q = std::floor(q);
  if (q < lo) return special::tails_from_log(special::kNegInf, true);
  if (q >= hi) return special::tails_from_log(special::kNegInf, false);
  // A symmetric law cut at its centre: an exact tie for quantiles.
  if ((2 * m == N && 2 * q + 1 == k) || (2 * k == N && 2 * q + 1 == m)) {
    const double half = -0.69314718055994530942;
    return {half, half, true};
  }
  return special::count_tails::lighter_tails(q < k * (m / N),
      [&] { return special::count_tails::log_tail(Law(k - q, N, N - m, k)); },
      [&] { return special::count_tails::log_tail(Law(q + 1, N, m, k)); });
}
inline double quantile(double p, double N, double m, double k, bool lower_tail, bool log_p,
                       bool fuzz) {
  return special::count_tails::newton_quantile(
      std::max(0.0, k - (N - m)), std::min(k, m), k * (m / N), p, lower_tail, log_p, fuzz, false,
      [&](double q) { return tails(q, N, m, k); },
      [&](double x) { return special::count_tails::hyper_log_mass(x, N, m, k); });
}

}  // namespace hyper_dpqr_detail

inline double dhyper(double x, double m, double N, double k, bool log) {
  if (!hyper_dpqr_detail::valid(N, m, k) || std::isnan(x)) {
    return std::numeric_limits<double>::quiet_NaN();
  }
  const double l = special::count_tails::hyper_log_mass(x, N, m, k);
  return log ? l : std::exp(l);
}

inline double phyper(double q, double m, double N, double k, bool lower_tail,
                     bool log_p) {
  if (!hyper_dpqr_detail::valid(N, m, k) || std::isnan(q)) {
    return std::numeric_limits<double>::quiet_NaN();
  }
  return special::tail_probability(hyper_dpqr_detail::tails(q, N, m, k), lower_tail, log_p);
}

// Smallest x with P(X <= x) >= p (R's discrete-quantile convention).
inline double hyper_sampling_quantile(double p, double m, double N, double k, bool lower_tail,
                     bool log_p) {
  if (!hyper_dpqr_detail::valid(N, m, k) || std::isnan(p)) {
    return std::numeric_limits<double>::quiet_NaN();
  }
  if (log_p) p = std::exp(p);
  if (!(p >= 0.0 && p <= 1.0)) return std::numeric_limits<double>::quiet_NaN();
  if (!lower_tail) p = 1.0 - p;
  const double lo = std::max(0.0, k - (N - m)), hi = std::min(k, m);
  if (p == 0.0) return lo;
  if (p == 1.0) return hi;
  p *= 1.0 - 1000.0 * DBL_EPSILON;
  return hyper_dpqr_detail::quantile(p, N, m, k, true, false, false);
}

inline double qhyper(double p,double m,double N,double k,bool lower_tail,bool log_p) {
  if(!hyper_dpqr_detail::valid(N,m,k)) return special::kNaN;
  const double lo=std::max(0.0,k-(N-m)),hi=std::min(k,m);
  if(std::isnan(p) || (log_p?p>0:p<0 || p>1)) return special::kNaN;
  if(p==(log_p?special::kNegInf:0)) return lower_tail?lo:hi;
  if(p==(log_p?0:1)) return lower_tail?hi:lo;
  return hyper_dpqr_detail::quantile(p,N,m,k,lower_tail,log_p,true);
}

template <typename Rng>
inline double rhyper(Rng &rng, double m, double N, double k) {
  return hyper_sampling_quantile(rng.runif(0.0, 1.0), m, N, k, true, false);
}

}  // namespace distributions
}  // namespace cppunivariate
