// Burr and inverse Burr with shape2 and scale held. Output order is
// shape1, shape2, scale. A zero upper bound on overflow means unbounded above.
#pragma once
#include "betatransfer64.hpp"

namespace certified64::burrrate {
enum class Family { Burr, Inverse };
struct Fit {
  Result<3> result;
  gamma::Interval shape{0,0};
  unsigned bits = 0;
};

inline Fit fit(cppunivariate::span xs, Family family, double power, double scale) {
  namespace g = gamma::detail;
  if (xs.empty() || !g::valid(power) || !g::valid(scale)) return {{Status::Invalid}};
  for (double x : xs) if (!g::valid(x)) return {{Status::Invalid}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  const auto p = g::rational(power), c = g::rational(scale);
  for (unsigned bits : {160u, 384u, 1280u}) {
    const kumar::detail::Grid grid(bits);
    beta::detail::Data data;
    for (double x : xs)
      betatransfer::detail::add_power(data,grid,g::rational(x),c,p,false);
    // If t/(1-t)=(x/c)^p the Burr statistic is -log(1-t).
    // Inverse Burr uses -log(t). The optimum is the reciprocal mean.
    const auto& sum = family == Family::Burr ? data.y : data.x;
    if (sum.lo >= 0) continue;
    const g::Int n = grid.unit*xs.size();
    const gamma::Rat lo(n,-sum.lo);
    const auto word = g::rounded(lo);
    if (word == g::infinity) return {{Status::OutOfRange}, {lo,0}, bits};
    if (sum.hi >= 0) continue;
    const gamma::Rat hi(n,-sum.hi);
    if (word != g::rounded(hi)) continue;
    return {{Status::Certified, std::array<double,3>{g::value(word),power,scale}, word != 0},
            {lo,hi}, bits};
  }
  return {{Status::Unresolved}};
}
}  // namespace certified64::burrrate
