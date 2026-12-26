// Exact reciprocal-sum pilot. See inverse64.md.
#pragma once
#include "lomax64.hpp"

namespace certified64::inverse {
enum class Hold { Neither, Mean, Shape };

namespace detail {
using counts::nb::Rat;
using lomax::detail::rational;
using kumar::detail::infinity;
using kumar::detail::value;

inline bool valid(double x) {
  const auto w = exact::bits(x);
  return w > 0 && w < infinity;
}

inline std::uint64_t rounded(const Rat& q) {
  return kumar::detail::nearest(numerator(q), denominator(q));
}

// Merge similarly sized fractions. Each input contributes at most 53
// odd denominator bits, plus a shared power of two in the final sum.
inline Rat reciprocal_sum(const double* x, std::size_t n) {
  if (n == 1) return Rat(1)/rational(*x);
  const auto m = n/2;
  return reciprocal_sum(x,m) + reciprocal_sum(x+m,n-m);
}
}  // namespace detail

inline Result<1> invexp(cppunivariate::span xs) {
  if (xs.empty()) return {Status::Invalid};
  for (double x : xs) if (!detail::valid(x)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  const auto w = detail::rounded(detail::Rat(xs.size())/
                                 detail::reciprocal_sum(xs.data(),xs.size()));
  return {Status::Certified, std::array<double,1>{detail::value(w)}};
}

// Return the full (mean,shape) pair, copying any held word unchanged.
inline Result<2> invgauss(cppunivariate::span xs, Hold hold = Hold::Neither,
                          double fixed = 0.) {
  using detail::Rat;
  if (xs.empty() || (hold != Hold::Neither && !detail::valid(fixed)))
    return {Status::Invalid};
  for (double x : xs) if (!detail::valid(x)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  const Rat n(xs.size());
  Rat total(0);
  for (double x : xs) total += detail::rational(x);
  const Rat mean = hold == Hold::Mean ? detail::rational(fixed) : Rat(total/n);
  const auto m = detail::rounded(mean);
  if (hold == Hold::Shape)
    return {Status::Certified, std::array<double,2>{detail::value(m),fixed}};

  // Exact expansion of sum (x-mean)^2/(mean^2*x). Rounding the mean
  // first would change the optimum even for two adjacent observations.
  const Rat residual = detail::reciprocal_sum(xs.data(),xs.size()) +
                       (total/mean - 2*n)/mean;
  if (residual == 0) return {Status::Unbounded};
  const auto s = detail::rounded(n/residual);
  if (s == detail::infinity) return {Status::OutOfRange};
  return {Status::Certified, std::array<double,2>{detail::value(m),detail::value(s)}, s!=0};
}
}  // namespace certified64::inverse
