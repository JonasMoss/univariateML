// Conway–Maxwell–Poisson rate with fixed dispersion. See cmp64.md.
#pragma once
#include "arb64.hpp"
#include "cppunivariate/core/span.hpp"
#include <vector>

namespace certified64::cmp {
namespace detail {
using balls::Ball;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff) << 52;

inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}

// Compare model mean and sample mean at the upper midpoint of word w.
// Zero denotes an unresolved sign, never a certified equality.
struct Score {
  Ball n, total, nu;
  std::vector<Ball> factors{Ball(1)};  // (k+1)^(-nu)

  int sign(Word w) {
    const Ball next = w+1 == infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
    const Ball c = (Ball::binary(value(w))+next)/2;
    Ball weight(1), delta = -total, partial = delta;
    for (unsigned k = 0; k < 4096; ++k) {
      if (k == factors.size()) {
        Ball a;
        arb_pow(a.raw(),Ball(k+1).raw(),nu.raw(),balls::prec);
        factors.push_back(1/a);
      }
      const Ball q = c*factors[k];
      if (delta+n > 0) {
        // All missing terms are positive. Their weights are bounded
        // by weight*q^j for j>=1 since successive ratios decrease.
        if (partial > 0) return 1;
        if (q < 1) {
          const Ball gap = 1-q;
          const Ball bound = weight*q/gap*(delta+n/gap);
          if (partial+bound < 0) return -1;
        }
      }
      weight *= q;
      delta += n;
      partial += delta*weight;
    }
    return 0;
  }
};
}  // namespace detail

inline Result<1> fit(cppunivariate::basic_span<std::int64_t> xs, double nu) {
  using balls::Ball;
  if (xs.empty() || !std::isfinite(nu) || nu < 0) return {Status::Invalid};
  balls::Precision guard(256);
  const Ball n(xs.size());
  Ball total;  // At most 127 bits for int64 observations and 64-bit size.
  for (auto x : xs) {
    if (x < 0) return {Status::Invalid};
    total += x;
  }
  if (arb_is_zero(total.raw())) return {Status::Certified,std::array<double,1>{0.}};
  if (nu == 0 || nu == 1) {
    const auto d = balls::rounded(total/(nu == 0 ? total+n : n));
    if (!d) return {Status::Unresolved};
    return {Status::Certified,std::array<double,1>{*d},nu != 0 || *d < 1};
  }
  if (total > n*1024 || nu > 4096) return {Status::Unresolved};
  detail::Score score{n,total,Ball::binary(nu)};
  detail::Word lo = 0, hi = detail::infinity;
  while (lo < hi) {
    const auto mid = lo+(hi-lo)/2;
    const int s = score.sign(mid);
    if (s == 0) return {Status::Unresolved};
    if (s < 0) lo = mid+1;
    else hi = mid;
  }
  if (lo == detail::infinity) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{detail::value(lo)}};
}
}  // namespace certified64::cmp
