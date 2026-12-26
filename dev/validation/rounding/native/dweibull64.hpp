// Joint type I discrete Weibull. See dweibull64.md for the inclusion test.
#pragma once
#include "arb64.hpp"
#include "result64.hpp"
#include "cppunivariate/core/span.hpp"
#include <algorithm>
#include <cstdint>
#include <map>
#include <vector>

namespace certified64::dweibull {
namespace detail {
using namespace balls;

struct Cell {
  Ball weight, x, y;
  bool at_zero;
};

// u = log(-log(shape1)) + beta*center. In each shifted cell the log
// mass is -A + log(1-exp(-D)), D = B-A. At zero A vanishes identically.
inline std::optional<Derivatives> derivatives(const std::vector<Cell>& cells,
                                               const Ball& u, const Ball& beta) {
  Derivatives z{0,0,0,0,0};
  for (const auto& cell : cells) {
    const auto& [w, x, y, at_zero] = cell;
    const Ball A = at_zero ? Ball(0) : exp(u+beta*x);
    const Ball B = exp(u+beta*y);
    const Ball D = B-A;
    if (!(D > 0)) return std::nullopt;
    const Ball Ax = A*x, Axx = Ax*x;
    const Ball E = B*y-Ax, F = B*y*y-Axx;
    const Ball gap = -expm1(-D);
    if (!(gap > 0)) return std::nullopt;
    const Ball t = exp(-D)/gap, v = t/gap;
    z.g += w*(t*D-A);
    z.h += w*(t*E-Ax);
    z.p += w*(A-t*D+v*D*D);
    z.q += w*(Ax-t*E+v*D*E);
    z.r += w*(Axx-t*F+v*E*E);
  }
  return z;
}

inline Result<2> solve(const std::map<std::int64_t,int>& counts, int n) {
  // Log cell midpoints supply an initial scale and a fixed dyadic shift.
  // Form k+1 and k+1/2 in Arb, including at INT64_MAX.
  Ball total = 0;
  std::vector<Ball> mid;
  for (const auto& [k, w] : counts) {
    mid.push_back(log(Ball(k)+pow2(-1)));
    total += w*mid.back();
  }
  const Ball center = (total/n).mid();
  Ball sum = 0;
  std::vector<Cell> cells;
  for (const auto& [k, w] : counts) {
    const Ball delta = mid[cells.size()]-center;
    sum += w*delta*delta;
    cells.push_back({w, k ? log(Ball(k))-center : Ball(0), log(Ball(k)+1)-center, k == 0});
  }
  if (!(sum > 0)) return {Status::Unresolved};
  Ball u = 0, b = (1/sqrt(sum/n)).mid();
  const auto evaluate = [&](const Ball& a, const Ball& beta) {
    return derivatives(cells, a, beta);
  };
  for (int j=0; j<96 && b>0; ++j) {
    std::optional<std::pair<Ball,Ball>> box;
    const bool again = step(evaluate, u, b, box);
    if (box && box->second > 0) {
      const auto& [shifted, beta] = *box;
      const auto q = rounded(exp(-exp(shifted-beta*center)));
      const auto shape = rounded(beta);
      if (q && shape)
        return {Status::Certified, std::array<double,2>{*q,*shape},
                *q > 0 && *q < 1 && *shape > 0};
    }
    if (!again) break;
  }
  return {Status::Unresolved};
}
}  // namespace detail

inline Result<2> fit(cppunivariate::basic_span<std::int64_t> xs) {
  if (xs.empty()) return {Status::Invalid};
  const auto [lo, hi] = std::minmax_element(xs.begin(), xs.end());
  if (*lo < 0) return {Status::Invalid};
  if (*hi-*lo < 2) return {Status::Unattained};
  if (xs.size() > 4096) return {Status::Unresolved};
  std::map<std::int64_t,int> counts;
  for (auto k : xs) ++counts[k];
  for (int bits : {128,256,512,1024}) {
    balls::Precision guard(bits);
    auto fit = detail::solve(counts, static_cast<int>(xs.size()));
    if (fit.status == Status::Certified) return fit;
  }
  return {Status::Unresolved};
}
}  // namespace certified64::dweibull
