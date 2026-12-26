// Fixed-transform beta pilot. Both holds and outputs use beta order, i.e.
// (shape3, shape1) for GB2 and F-Pareto and (shape1, shape2) otherwise.
#pragma once
#include "beta64.hpp"

namespace certified64::betatransfer {
enum class Family { BetaPrime, Nonstandard, Generalized, GB2, FPareto };

struct Transform {
  Family family;
  double lower = 0., upper = 1., scale = 1., power = 1.;
};

namespace detail {
typedef counts::nb::Bounds Bounds;
typedef counts::nb::Rat Rat;
typedef counts::nb::Int Int;

inline bool finite(double x) {
  return (exact::bits(x) & ~(exact::Word(1)<<63)) < kumar::detail::infinity;
}

inline Rat signed_value(double x) {
  const Rat r = inverse::detail::rational(x);
  return (exact::bits(x) >> 63) ? -r : r;
}

// d = p * abs(log(y/B)). Keep d and both log statistics on the
// beta score grid. Evaluate exp only at nonpositive arguments.
inline bool add_power(beta::detail::Data& data, const kumar::detail::Grid& grid,
                      const Rat& y, const Rat& scale, const Rat& power, bool bounded) {
  const bool below = y < scale;
  const auto z = counts::nb::log_bounds(below ? scale/y : y/scale, grid.bits);
  const Int p = numerator(power), q = denominator(power);
  const Bounds d{(z.lo*p)/q, (z.hi*p+q-1)/q};
  const Bounds t{grid.exponential(d.hi).lo, grid.exponential(d.lo).hi};
  if (bounded) {
    // Generalized beta has t=exp(-d). The gap must exclude zero.
    if (t.hi >= grid.unit) return false;
    const auto gap = grid.log_gap(t);
    data.x.lo -= d.hi;
    data.x.hi -= d.lo;
    data.y.lo -= gap.hi;
    data.y.hi -= gap.lo;
  } else {
    // For GB2 and F-Pareto the larger probability is 1/(1+exp(-d)).
    const auto lo = counts::nb::log_bounds(Rat(grid.unit+t.lo,grid.unit),grid.bits);
    const auto hi = counts::nb::log_bounds(Rat(grid.unit+t.hi,grid.unit),grid.bits);
    auto& small = below ? data.x : data.y;
    auto& large = below ? data.y : data.x;
    small.lo -= d.hi + hi.hi;
    small.hi -= d.lo + lo.lo;
    large.lo -= hi.hi;
    large.hi -= lo.lo;
  }
  return true;
}
}  // namespace detail

inline beta::Fit fit(cppunivariate::span xs, const Transform& t,
                     beta::Hold hold = beta::Hold::Neither, double fixed = 0.) {
  const bool affine = t.family == Family::Nonstandard;
  const bool bounded = t.family == Family::Generalized;
  const bool shifted = affine || t.family == Family::FPareto;
  const bool powered = !affine && t.family != Family::BetaPrime;
  if (xs.empty() || (hold != beta::Hold::Neither && !inverse::detail::valid(fixed)) ||
      (shifted && !detail::finite(t.lower)) || (affine && !detail::finite(t.upper)) ||
      (!affine && !inverse::detail::valid(t.scale)) ||
      (powered && !inverse::detail::valid(t.power))) return {{Status::Invalid}};

  const detail::Rat lower = shifted ? detail::signed_value(t.lower) : detail::Rat(0);
  const detail::Rat scale = affine ? detail::signed_value(t.upper)-lower :
                                    inverse::detail::rational(t.scale);
  const detail::Rat power = powered ? inverse::detail::rational(t.power) : detail::Rat(1);
  bool constant = true;
  for (double x : xs) {
    if (!detail::finite(x)) return {{Status::Invalid}};
    const detail::Rat y = detail::signed_value(x)-lower;
    if (y <= 0 || ((affine || bounded) && y >= scale)) return {{Status::Invalid}};
    constant &= detail::signed_value(x) == detail::signed_value(xs[0]);
  }
  if (constant && hold == beta::Hold::Neither) return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};

  beta::detail::Data data;
  data.n = xs.size();
  const kumar::detail::Grid grid(beta::detail::bits);
  for (double x : xs) {
    const detail::Rat y = detail::signed_value(x)-lower;
    if (power == 1) {
      if (affine || bounded) data.add(y/scale);
      else data.add(y/(scale+y));
    } else if (!detail::add_power(data,grid,y,scale,power,bounded)) {
      return {{Status::Unresolved}};
    }
  }
  // Avoid an undefined proposal when the log means are too close to zero.
  if (data.x.hi >= 0 || data.y.hi >= 0) return {{Status::Unresolved}};
  try {
    return beta::detail::propose(data,hold,hold == beta::Hold::Neither ?
      detail::Rat(0) : inverse::detail::rational(fixed));
  } catch (const std::domain_error&) {
    return {{Status::Unresolved}};
  } catch (const std::overflow_error&) {
    return {{Status::Unresolved}};
  }
}
}  // namespace certified64::betatransfer
