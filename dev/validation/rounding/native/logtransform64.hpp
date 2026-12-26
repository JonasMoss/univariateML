// Binary64 estimates on exact log and log-odds transforms. See logtransform64.md.
#pragma once
#include "lomax64.hpp"

namespace certified64::logtransform {
enum class Family { LogNormal, LogitNormal };
enum class Hold { Neither, Location, Scale };

struct Fit {
  Result<2> pair;
  unsigned precision = 0;
  std::vector<counts::nb::Bounds> logs = {};
};

namespace detail {
using counts::nb::Bounds;
using counts::nb::Int;
using counts::nb::Rat;
using exact::Word;
using kumar::detail::infinity;
using kumar::detail::value;
constexpr Word sign = Word(1) << 63;

inline Rat argument(double x, Family family) {
  const auto r = lomax::detail::rational(x);
  return family == Family::LogNormal ? r : Rat(r/(1-r));
}

// The shared logarithm routine requires an argument >= 1. Reserve an
// extra grid unit on each side for independent exponential replay.
inline Bounds logarithm(const Rat& r, unsigned bits) {
  if (r == 1) return {0, 0};
  const auto b = counts::nb::log_bounds(r < 1 ? Rat(1/r) : r, bits);
  return r < 1 ? Bounds{-b.hi-1, -b.lo+1} : Bounds{b.lo-1, b.hi+1};
}

// Detect exact cancellation only if the sum box contains zero.
inline counts::nb::Ratio product(const Rat* x, std::size_t n) {
  if (n == 1) return {numerator(*x), denominator(*x)};
  const auto k = n/2;
  const auto a = product(x, k);
  const auto b = product(x+k, n-k);
  return {a.num*b.num, a.den*b.den};
}

inline Word nearest(const Int& p, const Int& q) {
  if (p < 0) return sign | kumar::detail::nearest(-p, q);
  return kumar::detail::nearest(p, q);
}

// Compare p/q to squared upper midpoints. The midpoint above the last
// finite word belongs to the virtual even successor.
inline Word root(const Int& p, const Int& q) {
  Word lo = 0, hi = infinity;
  const Int lhs = p << 2150;
  while (lo < hi) {
    const Word w = lo+(hi-lo)/2;
    const auto d = exact::unpack(w);
    const Int mid = Int(2*d.mantissa+1) << d.shift;
    const Int rhs = q*mid*mid;
    if (lhs > rhs || (lhs == rhs && (w & 1))) lo = w+1;
    else hi = w;
  }
  return lo;
}

// logs are in units of 1/unit. The location interval has denominator
// factor*unit. Keep its full precision when enclosing squared residuals.
inline Word spread(const std::vector<Bounds>& logs, const Int& unit,
                   const Bounds& center, const Int& factor) {
  Bounds sum{0, 0};
  for (const auto& b : logs) {
    const Int lo = b.lo*factor - center.hi, hi = b.hi*factor - center.lo;
    const Int ll = lo*lo, hh = hi*hi;
    sum.lo += std::min({ll, hh, Int(lo*hi)});
    sum.hi += std::max(ll, hh);
  }
  if (sum.lo <= 0) return 0;
  const Int den = unit*unit*factor*factor*logs.size();
  const Word w = root(sum.lo, den);
  return w == root(sum.hi, den) ? w : 0;
}
} // namespace detail

inline Fit fit(cppunivariate::span xs, Family family,
               Hold hold = Hold::Neither, double fixed = 0.) {
  using namespace detail;
  const auto w = exact::bits(fixed);
  if (xs.empty() || (hold == Hold::Location && (w & ~sign) >= infinity) ||
      (hold == Hold::Scale && (w == 0 || w >= infinity))) return {{Status::Invalid}};
  const bool odds = family == Family::LogitNormal;
  const Word first = exact::bits(xs[0]);
  bool constant = true;
  for (double x : xs) {
    const Word u = exact::bits(x);
    if (!u || u >= (odds ? kumar::detail::one : infinity)) return {{Status::Invalid}};
    constant &= u == first;
  }
  if (constant && (hold == Hold::Neither ||
      (hold == Hold::Location && !(w & ~sign) && first == exact::bits(odds ? .5 : 1.))))
    return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};

  std::vector<Rat> args;
  args.reserve(xs.size());
  for (double x : xs) args.push_back(argument(x, family));
  std::vector<Bounds> logs;
  logs.reserve(xs.size());
  std::optional<bool> zero;
  for (unsigned bits = 128; bits <= 2048; bits *= 2) {
    const Int unit = Int(1) << bits;
    logs.clear();
    Bounds center{0, 0};
    for (const auto& r : args) {
      logs.push_back(logarithm(r, bits));
      center.lo += logs.back().lo;
      center.hi += logs.back().hi;
    }
    Word loc = w;
    Int factor = xs.size();
    if (hold == Hold::Location) {
      const Rat magnitude = lomax::detail::rational(fixed);
      factor = denominator(magnitude);
      const Int a = numerator(magnitude)*unit;
      center.lo = center.hi = (w & sign) ? -a : a;
    } else {
      if (!zero && center.lo <= 0 && center.hi >= 0) {
        const auto p = product(args.data(), args.size());
        zero = p.num == p.den;
      }
      if (zero.value_or(false)) center = {0, 0};
      const Int den = unit*factor;
      loc = nearest(center.lo, den);
      if (loc != nearest(center.hi, den)) continue;
    }
    const Word sd = hold == Hold::Scale ? w : spread(logs, unit, center, factor);
    if (sd == 0 || sd == infinity) continue;
    return {{Status::Certified, std::array<double,2>{value(loc),value(sd)}},
            bits, std::move(logs)};
  }
  return {{Status::Unresolved}};
}
} // namespace certified64::logtransform
