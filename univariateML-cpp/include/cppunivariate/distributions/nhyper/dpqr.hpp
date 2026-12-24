#pragma once
#include "../../special/count_tails.hpp"
#include "../../special/tails.hpp"
#include "mle.hpp"
#include <cfloat>

namespace cppunivariate {
namespace distributions {
namespace nhyper_detail {
inline bool valid(double n, double m, double r) {
  return hyper_detail::is_count(n) && hyper_detail::is_count(m) &&
    hyper_detail::is_count(r) && r <= m &&
    static_cast<CPPUNIV_EXTENDED_REAL>(n) + m <= hyper_detail::kMaxCount;
}
// T <= q iff at least r white balls occur in q ordinary urn draws, so both
// tails are hypergeometric sums in the number of white balls.
inline special::LogTails tails(double q, double N, double m, double r) {
  typedef special::count_tails::Hyper Law;
  q = std::floor(q);
  if (q < r) return special::tails_from_log(special::kNegInf, true);
  if (r == 0 || q >= N - m + r) return special::tails_from_log(special::kNegInf, false);
  return special::count_tails::lighter_tails(r > q * (m / N),
      [&] { return special::count_tails::log_tail(Law(r, N, m, q)); },
      [&] { return special::count_tails::log_tail(Law(q - (r - 1), N, N - m, q)); });
}
inline double quantile(double p, double N, double m, double r, bool lower_tail, bool log_p,
                       bool fuzz) {
  return special::count_tails::newton_quantile(
      r, r == 0 ? 0 : N - m + r, r * ((N + 1) / (m + 1)), p, lower_tail, log_p, fuzz, false,
      [&](double q) { return tails(q, N, m, r); },
      [&](double x) { return nhyper_log_pmf(x, N - m, m, r); });
}
}
inline double dnhyper(double x, double m, double N, double r, bool log) {
  if (!hyper_detail::is_count(N) || N < m) return std::numeric_limits<double>::quiet_NaN();
  const double n = N - m;
  if (!nhyper_detail::valid(n,m,r) || std::isnan(x)) return std::numeric_limits<double>::quiet_NaN();
  const double lp = nhyper_log_pmf(x,n,m,r);
  return log ? lp : std::exp(lp);
}
inline double pnhyper(double q, double m, double N, double r, bool lower_tail, bool log_p) {
  if (!hyper_detail::is_count(N) || N < m) return std::numeric_limits<double>::quiet_NaN();
  const double n = N - m;
  if (!nhyper_detail::valid(n,m,r) || std::isnan(q)) return std::numeric_limits<double>::quiet_NaN();
  return special::tail_probability(nhyper_detail::tails(q,N,m,r),lower_tail,log_p);
}
inline double qnhyper(double p, double m, double N, double r, bool lower_tail, bool log_p) {
  if (!hyper_detail::is_count(N) || N < m) return std::numeric_limits<double>::quiet_NaN();
  const double n = N - m;
  if (!nhyper_detail::valid(n,m,r) || std::isnan(p) ||
      (log_p ? p > 0 : (p < 0 || p > 1))) return std::numeric_limits<double>::quiet_NaN();
  double lp = log_p ? p : std::log(p);
  double lo = r, hi = r == 0 ? 0 : n+r;
  if (lp == -std::numeric_limits<double>::infinity()) return lower_tail ? lo : hi;
  if (lp == 0) return lower_tail ? hi : lo;
  return nhyper_detail::quantile(p,N,m,r,lower_tail,log_p,true);
}
// Preserve the established inverse-sampler stream, independently of quantile fuzz.
inline double nhyper_sampling_quantile(double p, double m, double N, double r, bool lower_tail, bool log_p) {
  if (!hyper_detail::is_count(N) || N < m) return std::numeric_limits<double>::quiet_NaN();
  const double n = N - m;
  if (!nhyper_detail::valid(n,m,r) || std::isnan(p) ||
      (log_p ? p > 0 : (p < 0 || p > 1))) return std::numeric_limits<double>::quiet_NaN();
  double lp = log_p ? p : std::log(p);
  double lo = r, hi = r == 0 ? 0 : n+r;
  if (lp == -std::numeric_limits<double>::infinity()) return lower_tail ? lo : hi;
  if (lp == 0) return lower_tail ? hi : lo;
  if (lp > -0.6931471805599453) {
    lp = std::log(-std::expm1(lp)); lower_tail = !lower_tail;
  }
  return nhyper_detail::quantile(lower_tail ? lp-1000*DBL_EPSILON : lp+1000*DBL_EPSILON,
                                 N,m,r,lower_tail,true,false);
}
template <typename Rng>
inline double rnhyper(Rng &rng, double m, double N, double r) {
  if (!hyper_detail::is_count(N) || N < m) return std::numeric_limits<double>::quiet_NaN();
  return nhyper_sampling_quantile(rng.runif(0,1),m,N,r,true,false);
}
}  // namespace distributions
}  // namespace cppunivariate
