// Conway–Maxwell–binomial probability, size and dispersion held. See cmb64.md.
#pragma once
#include "arb64.hpp"
#include "cppunivariate/core/span.hpp"
#include <vector>

namespace certified64::cmb {
namespace detail {
using balls::Ball;
using Word = std::uint64_t;

inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}

inline std::optional<double> search(std::int64_t n, const Ball& nu,
                                    std::int64_t m, std::int64_t total) {
  // Divide out (1-p)^n. The sign of this polynomial in the odds
  // is the sign of the logit score, hence of the target minus p.
  std::vector<Ball> a(n+1);
  for (std::int64_t j=0; j<=n/2; ++j) {
    Ball bin, w;
    arb_bin_uiui(bin.raw(),n,j,balls::prec);
    arb_pow(w.raw(),bin.raw(),nu.raw(),balls::prec);
    a[j] = (total-m*j)*w;
    a[n-j] = (total-m*(n-j))*w;
  }
  Word lo = 0, hi = 0x3ff0000000000000ULL;
  while (lo < hi) {
    const Word mid = lo+(hi-lo)/2;
    const Ball p = (Ball::binary(value(mid))+Ball::binary(value(mid+1)))/2;
    const Ball odds = p/(1-p);
    Ball score = a[n];
    for (std::int64_t j=n; j>0; --j) score = score*odds+a[j-1];
    if (score > 0 || (arb_is_zero(score.raw()) && (mid & 1))) lo = mid+1;
    else if (score < 0 || arb_is_zero(score.raw())) hi = mid;
    else return {};
  }
  return value(lo);
}
}  // namespace detail

inline Result<1> fit(cppunivariate::basic_span<std::int64_t> xs, std::int64_t size,
                     double nu) {
  using balls::Ball;
  if (xs.empty() || size < 0 || size > 10000000 || !std::isfinite(nu))
    return {Status::Invalid};
  for (auto x : xs) if (x < 0 || x > size) return {Status::Invalid};
  if (size == 0) return {Status::Multiple};
  if (xs.size() > 1048576) return {Status::Unresolved};
  const std::int64_t m = xs.size(), capacity = m*size;
  std::int64_t total = 0;
  for (auto x : xs) total += x;
  auto result = [](double p) { return Result<1>{Status::Certified, std::array<double,1>{p}}; };
  if (total == 0) return result(0);
  if (total == capacity) return result(1);
  if (2*total == capacity) return result(0.5);
  for (slong bits : {160,384,1152}) {
    balls::Precision guard(bits);
    if (size == 1 || nu == 1) {
      if (auto p = balls::rounded(Ball(total)/capacity)) return result(*p);
    } else {
      if (size > 4096 || std::abs(nu) > 65536) return {Status::Unresolved};
      if (auto p = detail::search(size,Ball::binary(nu),m,total)) return result(*p);
    }
  }
  return {Status::Unresolved};
}
}  // namespace certified64::cmb
