// Double Pareto with a held kink or two held rates.
#pragma once
#include "inverse64.hpp"
#include <algorithm>

namespace certified64::doublepareto {
enum class Face { None, Pareto, Power };
struct Fit {
  Status status;
  // The scale interval is a singleton for a unique fit.
  double scale_lo = 0., scale_hi = 0., left_rate = 0., right_rate = 0.;
  Face face = Face::None;
  unsigned bits = 0;
};

namespace detail {
using counts::nb::Int;
using counts::nb::Rat;
using counts::nb::Bounds;
using inverse::detail::valid;
using inverse::detail::rational;
using inverse::detail::rounded;
using kumar::detail::value;

// L and R are interval sums on the same integer grid. The rate inverses
// have common cross-term sqrt(L R)/n. Integer sqrt rounds downward.
inline std::optional<exact::Word> rate(const Bounds& sum, const Bounds& cross,
                                       const Int& n_grid) {
  if (sum.lo <= 0) return std::nullopt;
  const auto lo = rounded(Rat(n_grid,sum.hi+cross.hi));
  const auto hi = rounded(Rat(n_grid,sum.lo+cross.lo));
  if (lo != hi) return std::nullopt;
  return lo;
}
}  // namespace detail

inline Fit fit_rates(cppunivariate::span xs, double scale) {
  using namespace detail;
  if (xs.empty() || !valid(scale)) return {Status::Invalid};
  const auto s = exact::bits(scale);
  bool below = false, above = false;
  for (double x : xs) {
    if (!valid(x)) return {Status::Invalid};
    below |= exact::bits(x) < s;
    above |= exact::bits(x) > s;
  }
  if (!below && !above) return {Status::Unbounded};
  if (!below || !above)
    return {Status::Unattained,0.,0.,0.,0.,below ? Face::Power : Face::Pareto};
  if (xs.size() > 4096) return {Status::Unresolved};
  const Rat c = rational(scale);
  for (unsigned bits : {160u, 320u, 640u}) {
    Bounds l{0,0}, r{0,0};
    for (double x : xs) {
      const Rat y = rational(x);
      const auto term = counts::nb::log_bounds(y < c ? c/y : y/c,bits);
      auto& sum = y < c ? l : r;
      sum.lo += term.lo;
      sum.hi += term.hi;
    }
    const Bounds cross{sqrt(Int(l.lo*r.lo)),sqrt(Int(l.hi*r.hi))+1};
    const Int n_grid = Int(xs.size()) << bits;
    const auto a = rate(l,cross,n_grid), b = rate(r,cross,n_grid);
    if (!a || !b) continue;
    if (*a == kumar::detail::infinity || *b == kumar::detail::infinity)
      return {Status::OutOfRange};
    return {Status::Certified,scale,scale,value(*a),value(*b),Face::None,bits};
  }
  return {Status::Unresolved};
}

// An integer rank selects the closed interval between successive
// observations, which can coincide.
inline Fit fit_scale(cppunivariate::span xs, double left, double right) {
  using namespace detail;
  if (xs.empty() || !valid(left) || !valid(right)) return {Status::Invalid};
  for (double x : xs) if (!valid(x)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  std::vector<exact::Word> words;
  words.reserve(xs.size());
  for (double x : xs) words.push_back(exact::bits(x));
  std::sort(words.begin(),words.end());
  const Rat a = rational(left), b = rational(right);
  const Rat rank = b*xs.size()/(a+b);
  const auto k = (numerator(rank)/denominator(rank)).convert_to<std::size_t>();
  const auto lo = words[denominator(rank)==1 ? k-1 : k], hi = words[k];
  return {lo==hi ? Status::Certified : Status::Multiple,value(lo),value(hi),left,right};
}
}  // namespace certified64::doublepareto
