// Joint discretized normal research pilot. See dnorm64.md for scope.
#pragma once
#include "arb64.hpp"
#include "result64.hpp"
#include <cppunivariate/core/span.hpp>
#include <flint/arb_hypgeom.h>
#include <algorithm>
#include <cstdint>
#include <functional>
#include <vector>

namespace certified64::dnorm {
namespace detail {
typedef balls::Ball Ball;
struct Cell {
  Ball count, x, y;
};

inline Ball erfc(const Ball& t) {
  Ball result;
  arb_hypgeom_erfc(result.raw(), t.raw(), balls::prec);
  return result;
}

struct Score {
  std::vector<Cell> data;
  Ball root2 = balls::sqrt(2);
  Ball normalizer = balls::sqrt(2*balls::pi());

  // Score and negative Hessian in the affine endpoint chart (u, b).
  std::optional<balls::Derivatives> operator()(const Ball& u, const Ball& b) const {
    if (!(b > 0)) return std::nullopt;
    balls::Derivatives total{};
    for (const auto& cell : data) {
      const auto& [w, x, y] = cell;
      const Ball lo = u+b*x, hi = u+b*y;
      // Difference the smaller tails when both endpoints have the same sign.
      const Ball mass = lo > 0 ? (erfc(lo/root2)-erfc(hi/root2))/2
                               : (erfc(-hi/root2)-erfc(-lo/root2))/2;
      if (!(mass > 0)) return std::nullopt;
      const Ball a = balls::exp(-lo*lo/2)/(normalizer*mass);
      const Ball z = balls::exp(-hi*hi/2)/(normalizer*mass);
      const Ball gu = z-a, gb = z*y-a*x;
      total.g += w*gu;
      total.h += w*gb;
      total.p += w*(gu*gu+hi*z-lo*a);
      total.q += w*(gu*gb+hi*z*y-lo*a*x);
      total.r += w*(gb*gb+hi*z*y*y-lo*a*x*x);
    }
    return total;
  }
};

// Subtraction modulo 2^64 is exact for any ordered int64 endpoints.
inline std::uint64_t gap(std::int64_t hi, std::int64_t lo) {
  return static_cast<std::uint64_t>(hi)-static_cast<std::uint64_t>(lo);
}

inline Result<2> solve(const std::vector<std::int64_t>& xs, bool symmetric) {
  // Form the exact reflection center and endpoints before rounding, even
  // when max+1 or min+max would overflow int64.
  const Ball center = (Ball(xs.front())+Ball(xs.back())+1)/2;
  Score score;
  Ball mean = 0;
  for (std::size_t i = 0; i < xs.size();) {
    std::size_t j = i+1;
    while (j < xs.size() && xs[j] == xs[i]) ++j;
    const Ball x = Ball(xs[i])-center;
    score.data.push_back({j-i, x, x+1});
    mean += (j-i)*(x+x+1)/2;
    i = j;
  }
  mean /= xs.size();
  Ball variance = 0;
  for (const auto& cell : score.data) {
    const Ball distance = (cell.x+cell.y)/2-mean;
    variance += cell.count*distance*distance;
  }
  variance /= xs.size();
  if (!(variance > 0)) return {Status::Unresolved};
  Ball b = (1/balls::sqrt(variance)).mid();
  Ball u = (-mean*b).mid();
  for (int i = 0; i < 96; ++i) {
    std::optional<std::pair<Ball,Ball>> box;
    const bool more = balls::step(std::cref(score), u, b, box);
    if (box && box->second > 0) {
      // Reflection and uniqueness determine the exact mean for symmetric
      // samples, even at zero and at a tie between binary64 neighbors.
      const auto mu = balls::rounded(symmetric ? center : center-box->first/box->second);
      const auto sd = balls::rounded(1/box->second);
      if (mu && sd && *sd > 0)
        return {Status::Certified, std::array<double,2>{*mu, *sd}};
    }
    if (!more) break;
  }
  return {Status::Unresolved};
}
}  // namespace detail

// Coefficients in public order (mean, sd). Empty input is invalid.
inline Result<2> fit(cppunivariate::basic_span<std::int64_t> input) {
  if (input.empty()) return {Status::Invalid};
  const auto range = std::minmax_element(input.begin(), input.end());
  if (detail::gap(*range.second, *range.first) < 2) return {Status::Unattained};
  if (input.size() > 4096) return {Status::Unresolved};
  std::vector<std::int64_t> xs(input.begin(), input.end());
  std::sort(xs.begin(), xs.end());
  bool symmetric = true;
  for (std::size_t i = 0; i < (xs.size()+1)/2; ++i) {
    if (detail::gap(xs[i], xs.front()) != detail::gap(xs.back(), xs[xs.size()-1-i])) {
      symmetric = false;
      break;
    }
  }
  for (int bits : {128, 256, 512, 1024}) {
    balls::Precision guard(bits);
    const auto result = detail::solve(xs, symmetric);
    if (result.status == Status::Certified) return result;
  }
  return {Status::Unresolved};
}
}  // namespace certified64::dnorm
