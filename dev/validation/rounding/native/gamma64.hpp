// Research gamma-family fits. Public output order is shape, then scale
// (gamma and Nakagami) or rate (inverse gamma and log-gamma).
#pragma once
#include "digamma.hpp"
#include "inverse64.hpp"

namespace certified64::gamma {
enum class Family { Gamma, InvGamma, LogGamma, Nakagami };
enum class Hold { Neither, Shape, Other };

using counts::nb::Rat;
struct Interval { Rat lo, hi; };
struct Fit {
  Result<2> pair;
  Interval shape{0,0};
  unsigned bits = 0;
};

namespace detail {
using counts::nb::Int;
using counts::nb::Bounds;
using inverse::detail::rounded;
using inverse::detail::rational;
using inverse::detail::valid;
using kumar::detail::infinity;
using kumar::detail::value;

inline Bounds logarithm(const Rat& x, unsigned bits) {
  if (x >= 1) return counts::nb::log_bounds(x, bits);
  const auto b = counts::nb::log_bounds(1/x, bits);
  return {-b.hi, -b.lo};
}

struct Budget { unsigned bits, shifts, depth; };

// Mean of the transformed values, then the right-hand side of either
// log(k)-psi(k) = target (profile) or psi(k) = target (fixed rate).
struct Stats {
  Interval mean, target;
  bool profile;
};

inline Stats statistics(cppunivariate::span xs, Family family, Hold hold,
                        const Rat& fixed, unsigned bits) {
  const Int grid = Int(1) << bits;
  const Int den = grid*xs.size();
  Bounds logs{0,0}, transformed{0,0};
  Rat sum = 0;
  const bool nested = family == Family::LogGamma;
  const bool inv = family == Family::InvGamma;
  const bool naka = family == Family::Nakagami;
  if (inv) sum = inverse::detail::reciprocal_sum(xs.data(), xs.size());
  for (double x : xs) {
    Rat y = rational(x);
    if (nested) {
      const auto b = logarithm(y, bits);
      transformed.lo += b.lo;
      transformed.hi += b.hi;
      if (hold != Hold::Shape) {
        // Positive log(x) with x >= 1+2^-52 on a grid of at least 160 bits.
        if (b.lo <= 0) return {{0,0}, {0,0}, true};
        logs.lo += logarithm(Rat(b.lo, grid), bits).lo;
        logs.hi += logarithm(Rat(b.hi, grid), bits).hi;
      }
    } else {
      if (naka) y *= y;
      if (inv) y = 1/y;
      else sum += y;
      if (hold != Hold::Shape) {
        const auto b = logarithm(y, bits);
        logs.lo += b.lo;
        logs.hi += b.hi;
      }
    }
  }
  const Rat exact = sum/xs.size();
  const Interval mean = nested ? Interval{Rat(transformed.lo, den), Rat(transformed.hi, den)}
                               : Interval{exact, exact};
  if (hold == Hold::Shape || mean.lo <= 0) return {mean, {0,0}, false};
  if (hold == Hold::Other && !naka) {
    const auto b = logarithm(family == Family::Gamma ? Rat(1/fixed) : fixed, bits);
    return {mean, {Rat(logs.lo, den)+Rat(b.lo, grid), Rat(logs.hi, den)+Rat(b.hi, grid)},
            false};
  }
  // A held Nakagami scale fixes the gamma mean, not its rate.
  const bool held = hold == Hold::Other;
  const Rat correction = held ? Rat(exact/fixed - 1) : Rat(0);
  const auto l = logarithm(held ? fixed : mean.lo, bits);
  const auto h = mean.lo == mean.hi ? l : logarithm(mean.hi, bits);
  return {mean, {Rat(l.lo,grid)-Rat(logs.hi,den)+correction,
                 Rat(h.hi,grid)-Rat(logs.lo,den)+correction}, true};
}

inline Rat power_two(int e) {
  if (e < 0) return Rat(1, Int(1) << -e);
  return Rat(Int(1) << e);
}

// Return the sign of optimal shape minus x. Zero here means unresolved.
// The recurrence shift controls truncation error independently of grid size.
inline int sign(const Stats& s, const Rat& x, Budget b) {
  const unsigned shifts = x >= b.shifts ? 0 : b.shifts;
  const auto bound = digamma::enclose(x, shifts, b.bits);
  if (!bound) return 0;
  const Int grid = Int(1) << b.bits;
  const auto& psi = bound->psi;
  if (!s.profile) {
    if (Rat(psi.hi,grid) < s.target.lo) return 1;
    if (Rat(psi.lo,grid) > s.target.hi) return -1;
  } else {
    const auto z = shifts ? logarithm(x,b.bits) : bound->log_shifted;
    if (Rat(z.lo-psi.hi,grid) > s.target.hi) return 1;
    if (Rat(z.hi-psi.lo,grid) < s.target.lo) return -1;
  }
  return 0;
}

// If a trial point was too close for a strict decision, try to put a
// narrow certified bracket around it. Never assume the point was a root.
inline std::optional<Interval> around(const Stats& s, const Rat& x, Budget b) {
  const Rat d = x/(Int(1) << b.depth);
  if (sign(s,x-d,b) == 1 && sign(s,x+d,b) == -1) return Interval{x-d,x+d};
  return std::nullopt;
}

inline std::optional<Interval> bracket(const Stats& s, Budget b) {
  if (s.profile && s.target.lo <= 0) return std::nullopt;
  const int direction = sign(s,1,b);
  if (!direction) return around(s,1,b);
  // Expand from 1, then bisect the exponent to isolate one binade.
  int i = 0, j = 0;
  for (int step = 1; step <= 4096; step *= 2) {
    const int e = direction*step;
    const Rat x = power_two(e);
    const int t = sign(s,x,b);
    if (!t) return around(s,x,b);
    if (t > 0) i = e;
    else j = e;
    if (t != direction) break;
  }
  if (i >= j) return std::nullopt;
  while (j-i > 1) {
    const int e = i+(j-i)/2;
    const Rat x = power_two(e);
    const int t = sign(s,x,b);
    if (!t) return around(s,x,b);
    if (t > 0) i = e;
    else j = e;
  }
  Rat l = power_two(i), r = power_two(j);
  for (unsigned it = 0; it < b.depth; ++it) {
    const Rat x = (l+r)/2;
    const int t = sign(s,x,b);
    if (!t) return around(s,x,b);
    if (t > 0) l = x;
    else r = x;
  }
  // Widen by one step to give independent checkers room at both ends.
  const Rat step = r-l;
  return Interval{l-step, r+step};
}

inline Interval second(Family family, const Interval& m, const Interval& shape) {
  switch (family) {
    case Family::Gamma: return {m.lo/shape.hi, m.hi/shape.lo};
    case Family::Nakagami: return m;
    default: return {shape.lo/m.hi, shape.hi/m.lo};
  }
}
}  // namespace detail

inline Fit fit(cppunivariate::span xs, Family family, Hold hold = Hold::Neither,
               double fixed = 0.) {
  using namespace detail;
  if (xs.empty() || (hold != Hold::Neither && !valid(fixed))) return {{Status::Invalid}};
  const auto first = exact::bits(xs[0]);
  bool constant = true;
  for (double x : xs) {
    if (!valid(x) || (family == Family::LogGamma && exact::bits(x) <= kumar::detail::one))
      return {{Status::Invalid}};
    constant &= exact::bits(x) == first;
  }
  const Rat held = hold == Hold::Neither ? Rat(0) : rational(fixed);
  if (constant && (hold == Hold::Neither ||
      (hold == Hold::Other && family == Family::Nakagami &&
       rational(xs[0])*rational(xs[0]) == held)))
    return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  for (Budget b : {Budget{160,256,72}, Budget{320,1024,88}, Budget{640,4096,132}}) {
    const auto stats = statistics(xs,family,hold,held,b.bits);
    if (stats.mean.lo <= 0) continue;
    Interval shape{held,held};
    if (hold != Hold::Shape) {
      const auto root = bracket(stats,b);
      if (!root) continue;
      shape = *root;
    }
    // Enclose both public coordinates from the very same unrounded shape.
    const auto other = hold == Hold::Other ? Interval{held,held}
                                           : second(family,stats.mean,shape);
    const auto a = rounded(shape.lo), c = rounded(other.lo);
    if (a == infinity || c == infinity) return {{Status::OutOfRange}, shape, b.bits};
    if (a != rounded(shape.hi) || c != rounded(other.hi)) continue;
    return {{Status::Certified, std::array<double,2>{value(a),value(c)}, a != 0 && c != 0},
            shape, b.bits};
  }
  return {{Status::Unresolved}};
}
}  // namespace certified64::gamma
