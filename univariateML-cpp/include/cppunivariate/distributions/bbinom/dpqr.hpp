// Beta-binomial distribution: scalar d/p/q/r.
// Parameters: size in {0, 1, ...}, alpha > 0, beta > 0; support {0, ..., size}.
// Masses and tails are those of a 2x2-table law (special/count_tails.hpp):
// accurate at any size and shape, with tails summed outward by the ratio
// f(x+1)/f(x) = (N-x)/(x+1) * (alpha+x)/(beta+N-x-1) or by quadrature.

#pragma once

#include "../../special/count_tails.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include "../beta/dpqr.hpp"
#include "../binom/dpqr.hpp"

#include <algorithm>
#include <cmath>
#include <limits>

namespace cppunivariate {
namespace distributions {

inline bool bbinom_valid(double size, double alpha, double beta) {
  return std::isfinite(size) && size >= 0 && size == std::floor(size) && size <= 1e7 &&
         std::isfinite(alpha) && alpha > 0 && std::isfinite(beta) && beta > 0;
}

// log f(x) for integer 0 <= x <= size.
inline double bbinom_log_pmf(int x, int size, double alpha, double beta) {
  if (size == 0) return 0;
  return std::min(0.0, special::count_tails::BetaBinomial(x, size, alpha, beta).log_mass(0));
}

// Both tails. The lower one is the upper tail of the size - X failures.
inline special::LogTails bbinom_log_tails(double q, double size, double alpha, double beta) {
  typedef special::count_tails::BetaBinomial Law;
  q = std::floor(q);
  if (q < 0) return special::tails_from_log(special::kNegInf, true);
  if (q >= size) return special::tails_from_log(special::kNegInf, false);
  // A symmetric law cut at its centre: an exact tie for quantiles.
  if (alpha == beta && 2 * q + 1 == size) {
    const double half = -0.69314718055994530942;
    return {half, half, true};
  }
  const double ratio = beta / alpha;  // may be infinite
  return special::count_tails::lighter_tails(q < size / (1 + ratio),
      [&] { return special::count_tails::log_tail(Law(size - q, size, beta, alpha)); },
      [&] { return special::count_tails::log_tail(Law(q + 1, size, alpha, beta)); });
}

inline double dbbinom(double x, double size, double alpha, double beta, bool log) {
  if (!bbinom_valid(size, alpha, beta) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  if (x < 0 || x > size || x != std::floor(x))
    return log ? -std::numeric_limits<double>::infinity() : 0.0;
  const double ll = bbinom_log_pmf(static_cast<int>(x), static_cast<int>(size), alpha, beta);
  return log ? ll : std::exp(ll);
}

inline double pbbinom(double q, double size, double alpha, double beta, bool lower_tail,
                      bool log_p) {
  if (!bbinom_valid(size, alpha, beta) || std::isnan(q))
    return std::numeric_limits<double>::quiet_NaN();
  return special::tail_probability(bbinom_log_tails(q, size, alpha, beta), lower_tail, log_p);
}

// Smallest x with P(X <= x) >= p (lower tail) or P(X > x) <= p (upper tail).
inline double qbbinom(double p, double size, double alpha, double beta, bool lower_tail,
                      bool log_p) {
  if (!bbinom_valid(size, alpha, beta) || std::isnan(p) ||
      (log_p ? p > 0 : (p < 0 || p > 1)))
    return std::numeric_limits<double>::quiet_NaN();
  const int N = static_cast<int>(size);
  if (p == (log_p ? -std::numeric_limits<double>::infinity() : 0.0))
    return lower_tail ? 0 : N;
  if (p == (log_p ? 0.0 : 1.0)) return lower_tail ? N : 0;
  return special::count_tails::newton_quantile(
      0, N, size / (1 + beta / alpha), p, lower_tail, log_p, true, false,
      [&](double q) { return bbinom_log_tails(q, size, alpha, beta); },
      [&](double x) { return bbinom_log_pmf(static_cast<int>(x), N, alpha, beta); });
}

template <typename Rng>
inline double rbbinom(Rng &rng, double size, double alpha, double beta) {
  return rbinom(rng, size, rbeta(rng, alpha, beta));
}

}  // namespace distributions
}  // namespace cppunivariate
