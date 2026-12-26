// Yule–Simon shape from positive int64 observations.
#pragma once
#include "count64.hpp"

namespace certified64::yule {
namespace detail {
using counts::nb::Int;
using exact::Word;

// tail[j] = #{i : x_i >= j+1}. The shape score multiplied by rho
// is n - sum_j tail[j] * rho / (rho+j+1), strictly decreasing.
inline int sign(const std::vector<std::size_t>& tail, std::size_t n, Word w) {
  const auto c = counts::detail::cut(w);
  const Int p = numerator(c), q = denominator(c);
  // Sum a lower approximation to the subtracted terms. Each division
  // discards less than one grid unit, regardless of tail multiplicity.
  const Int target = Int(n) << 112, scaled = p << 112;
  Int sum = 0, den = p;
  for (auto frequency : tail) {
    den += q;
    sum += scaled * frequency / den;
  }
  if (sum > target) return -1;
  if (sum + tail.size() <= target) return 1;
  // Overlap is not evidence of a tie. Resolve it by exact binary splitting.
  const auto h = counts::nb::harmonic(tail,p+q,q,0,tail.size());
  const Int delta = n*q*h.den - p*h.num;
  return (delta > 0) - (delta < 0);
}
}  // namespace detail

inline Result<1> fit(cppunivariate::basic_span<std::int64_t> xs) {
  if (xs.empty()) return {Status::Invalid};
  std::int64_t top = 0;
  for (auto x : xs) {
    if (x <= 0) return {Status::Invalid};
    if (top < x) top = x;
  }
  if (top == 1) return {Status::Unattained};
  if (top > 4096) return {Status::Unresolved};
  std::vector<std::size_t> tail(top);
  for (auto x : xs) ++tail[x-1];
  for (std::size_t i = tail.size()-1; i; --i) tail[i-1] += tail[i];

  // Check both outer cuts before searching the interior.
  detail::Word lo = counts::detail::low, hi = counts::detail::high;
  if (detail::sign(tail,xs.size(),lo-1) <= 0 ||
      detail::sign(tail,xs.size(),hi) >= 0) return {Status::Unresolved};
  while (lo < hi) {
    const auto mid = lo+(hi-lo)/2;
    const auto s = detail::sign(tail,xs.size(),mid);
    if (s > 0 || (s == 0 && (mid & 1))) lo = mid+1;
    else hi = mid;
  }
  double rho;
  std::memcpy(&rho,&lo,sizeof rho);
  return {Status::Certified,std::array<double,1>{rho},true};
}
}  // namespace certified64::yule
