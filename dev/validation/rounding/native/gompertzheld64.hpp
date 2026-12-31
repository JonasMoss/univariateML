// Conditional Gompertz fits in public order (initial hazard a, growth b).
#pragma once
#include "inverse64.hpp"

namespace certified64::gompertzheld {
enum class Hold { A, B };
using counts::nb::Rat;
struct Fit {
  Result<2> pair;
  Rat lo = 0, hi = 0;
  unsigned bits = 0;
};

namespace detail {
using counts::nb::Int;
using counts::nb::Bounds;
using exact::Word;
using inverse::detail::rational;
using inverse::detail::rounded;
using kumar::detail::Grid;
using kumar::detail::infinity;
using kumar::detail::value;

inline Rat cut(Word w) {
  const auto d = exact::unpack(w);
  return Rat(Int(2*d.mantissa+1) << d.shift, Int(1) << 1075);
}

inline Fit finish(Hold held, double fixed, Word w, unsigned bits) {
  const Rat lo = w == 0 ? Rat(0) : cut(w-1);
  if (w == infinity) return {{Status::OutOfRange}, lo, 0, bits};
  std::array<double,2> words{fixed, fixed};
  words[held == Hold::A ? 1 : 0] = value(w);
  return {{Status::Certified,words,w != 0}, lo, cut(w), bits};
}

// t >= 0. Both grid rounding and exponential evaluation are outward.
inline Bounds decay(const Grid& grid, const Rat& t) {
  if (t == 0) return {grid.unit, grid.unit};
  const Int num = numerator(t) << grid.bits;
  const Int den = denominator(t);
  return {grid.exponential((num+den-1)/den).lo, grid.exponential(num/den).hi};
}

constexpr unsigned budgets[] = {128, 384, 1280, 2560, 5120};

// With b held, multiply numerator and denominator by exp(-b*max(x)).
inline Fit hazard(const std::vector<Rat>& xs, const Rat& top, double fixed) {
  const Rat b = rational(fixed);
  const Rat nb = xs.size()*b;
  for (unsigned bits : budgets) {
    const Grid grid(bits);
    const auto z = decay(grid,b*top);
    Bounds denom{0,0};
    for (const Rat& x : xs) {
      if (x == 0) continue;
      const auto y = decay(grid,b*(top-x));
      if (y.lo > z.hi) denom.lo += y.lo-z.hi;
      denom.hi += y.hi-z.lo;
    }
    if (denom.hi <= 0) continue;
    const Word w = rounded(nb*z.lo/denom.hi);
    if (w == infinity || (denom.lo > 0 && w == rounded(nb*z.hi/denom.lo)))
      return finish(Hold::B,fixed,w,bits);
  }
  return {{Status::Unresolved}};
}

// Sign of b^2 times the growth score, scaled by exp(-b*max(x)).
// All coefficients remain exact, including the sign-changing 1-b*x.
inline int growth_sign(const std::vector<Rat>& xs, const Rat& top, const Rat& a,
                       const Rat& sum, const Rat& initial, const Rat& b, unsigned& used) {
  const Rat t = b*top;
  // For t <= 1/2 we have exp(u)-1 <= 2u throughout [0,t].
  // Hence the drop from the initial score is at most 2*a*b*sum(x^3)/3,
  // bounded by 4*t*(sum-initial)/3. Avoid cancellation at tiny probes.
  if (2*t <= 1 && 4*t*(sum-initial) < 3*initial) return 1;
  for (unsigned bits : budgets) {
    used = std::max(used,bits);
    const Grid grid(bits);
    const auto z = decay(grid,t);
    Rat lo = 0, hi = 0;
    auto add = [&](const Rat& factor, const Bounds& y) {
      lo += factor*(factor < 0 ? y.hi : y.lo);
      hi += factor*(factor < 0 ? y.lo : y.hi);
    };
    add(b*b*sum,z);
    for (const Rat& x : xs) {
      if (x == 0) continue;
      add(-a,z);
      add(a*(1-b*x),decay(grid,b*(top-x)));
    }
    if (lo > 0) return 1;
    if (hi < 0) return -1;
  }
  return 0;
}

inline Fit growth(const std::vector<Rat>& xs, const Rat& top, double fixed) {
  const Rat a = rational(fixed);
  Rat sum = 0, squares = 0;
  for (const Rat& x : xs) {
    sum += x;
    squares += x*x;
  }
  const Rat initial = sum-a*squares/2;
  if (initial <= 0) return {{Status::Unattained}};
  Word i = 0, j = infinity;
  unsigned bits = 0;
  while (i < j) {
    const Word w = i+(j-i)/2;
    const int s = growth_sign(xs,top,a,sum,initial,cut(w),bits);
    if (!s) return {{Status::Unresolved}};
    if (s > 0) i = w+1;
    else j = w;
  }
  return finish(Hold::A,fixed,i,bits);
}
}  // namespace detail

inline Fit fit(cppunivariate::span xs, Hold held, double fixed) {
  if (xs.empty() || !inverse::detail::valid(fixed)) return {{Status::Invalid}};
  exact::Word top = 0;
  for (double x : xs) {
    const auto w = exact::bits(x);
    if (w == (exact::Word(1)<<63)) continue;  // negative zero
    if (w >= detail::infinity) return {{Status::Invalid}};
    top = std::max(top,w);
  }
  if (!top) return {{held == Hold::A ? Status::Multiple : Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  std::vector<Rat> data;
  data.reserve(xs.size());
  for (double x : xs) data.push_back(detail::rational(x));
  const Rat largest = detail::rational(detail::value(top));
  if (held == Hold::A) return detail::growth(data,largest,fixed);
  return detail::hazard(data,largest,fixed);
}
}  // namespace certified64::gompertzheld
