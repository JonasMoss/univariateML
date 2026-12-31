// Fixed-power transformed gamma pilots. Public order is shape1, shape2, scale.
#pragma once
#include "trgamma64.hpp"

namespace certified64::powergamma {
using trgamma::Family;
using trgamma::Fit;
enum class Hold { Power, BothShapes };

namespace detail {
namespace g = gamma::detail;
using g::Int;
using gamma::Rat;
using exact::Word;
using gamma::Interval;

struct Moments {
  Interval log_mean, gap;
};

// For p > 0 choose the largest observation A in the direct model,
// the smallest in the inverse. Then every normalized powered observation
// is exp(-p*abs(log(x/A))) <= 1. The gap is invariant to normalization.
inline Moments moments(cppunivariate::span xs, const Rat& p, const Rat& anchor,
                       bool inv, unsigned bits) {
  const kumar::detail::Grid grid(bits);
  const Int num = numerator(p), den = denominator(p);
  g::Bounds powers{0,0}, distances{0,0};
  for (double x : xs) {
    const Rat y = g::rational(x);
    const auto z = counts::nb::log_bounds(inv ? y/anchor : anchor/y,bits);
    const Int l = z.lo*num/den, h = (z.hi*num+den-1)/den;
    distances.lo += l;
    distances.hi += h;
    if (h == 0) {
      powers.lo += grid.unit;
      powers.hi += grid.unit;
    } else {
      powers.lo += grid.exponential(h).lo;
      powers.hi += grid.exponential(l).hi;
    }
  }
  // At least one observation equals A, so powers.lo >= grid.unit.
  const Int n = grid.unit*xs.size();
  const auto l = g::logarithm(Rat(powers.lo,n),bits);
  const auto h = g::logarithm(Rat(powers.hi,n),bits);
  const Interval lm{Rat(l.lo,grid.unit), Rat(h.hi,grid.unit)};
  return {lm, {lm.lo+Rat(distances.lo,n), lm.hi+Rat(distances.hi,n)}};
}

inline Rat integer_power(Rat x, unsigned p) {
  Rat y = 1;
  for (; p; p >>= 1) {
    if (p & 1) y *= x;
    if (p > 1) x *= x;
  }
  return y;
}

// Only used for a held shape when a cut comparison overlaps. Evaluate
// sum((x/c)^p) or sum((c/x)^p) exactly, merging balanced subtrees.
inline Rat trial_sum(const double* xs, std::size_t n, const Rat& c, unsigned p, bool inv) {
  if (n == 1) {
    const Rat x = g::rational(*xs);
    return integer_power(inv ? c/x : x/c,p);
  }
  const auto mid = n/2;
  return trial_sum(xs,mid,c,p,inv) + trial_sum(xs+mid,n-mid,c,p,inv);
}

inline std::optional<Word> scale(cppunivariate::span xs, const Rat& p, const Rat& anchor,
                                 bool inv, const Interval& lm, const Interval& k, unsigned bits) {
  // Bound log(scale/A) from the full real shape bracket. Retain the
  // implicit grid factor here and in the cut logarithm.
  const Rat lo = (lm.lo*(Int(1)<<bits)-g::logarithm(k.hi,bits).hi)/p;
  const Rat hi = (lm.hi*(Int(1)<<bits)-g::logarithm(k.lo,bits).lo)/p;
  const Interval target = inv ? Interval{-hi,-lo} : Interval{lo,hi};
  Word i = 0, j = g::infinity;
  while (i < j) {
    const Word w = i + (j-i)/2;
    const auto d = exact::unpack(w);
    const Rat c(Int(2*d.mantissa+1) << d.shift, Int(1) << 1075);
    const auto z = g::logarithm(c/anchor,bits);
    if (target.lo > z.hi) i = w+1;
    else if (target.hi < z.lo) j = w;
    else if (k.lo == k.hi && denominator(p) == 1 && p <= 16) {
      const Rat delta = trial_sum(xs.data(),xs.size(),c,p.convert_to<unsigned>(),inv)
                        - k.lo*xs.size();
      if (delta == 0) return w + (w & 1);
      if (inv ? delta < 0 : delta > 0) i = w+1;
      else j = w;
    } else return std::nullopt;
  }
  return i;
}
}  // namespace detail

inline Fit fit(cppunivariate::span xs, Family family, double power,
               Hold hold = Hold::Power, double fixed = 0.) {
  namespace g = gamma::detail;
  if (xs.empty() || !g::valid(power) || (hold == Hold::BothShapes && !g::valid(fixed)))
    return {{Status::Invalid}};
  const bool inv = family == Family::Inverse;
  auto extreme = exact::bits(xs[0]);
  bool constant = true;
  for (double x : xs) {
    if (!g::valid(x)) return {{Status::Invalid}};
    const auto w = exact::bits(x);
    constant &= w == extreme;
    if (inv ? w < extreme : w > extreme) extreme = w;
  }
  if (constant && hold == Hold::Power) return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  const auto anchor = g::rational(g::value(extreme)), p = g::rational(power);
  const gamma::Rat held = hold == Hold::BothShapes ? g::rational(fixed) : gamma::Rat(0);
  for (g::Budget b : {g::Budget{160,256,72}, g::Budget{320,1024,88}, g::Budget{640,4096,132}}) {
    const auto m = detail::moments(xs,p,anchor,inv,b.bits);
    gamma::Interval shape{held,held};
    if (hold == Hold::Power) {
      const auto root = g::bracket({{0,0},m.gap,true},b);
      if (!root) continue;
      shape = *root;
    }
    const auto word = g::rounded(shape.lo);
    if (word == g::infinity) return {{Status::OutOfRange},shape,b.bits};
    if (word != g::rounded(shape.hi)) continue;
    const auto c = detail::scale(xs,p,anchor,inv,m.log_mean,shape,b.bits);
    if (!c) continue;
    if (*c == g::infinity) return {{Status::OutOfRange},shape,b.bits};
    return {{Status::Certified, std::array<double,3>{g::value(word),power,g::value(*c)},
            word != 0 && *c != 0},shape,b.bits};
  }
  return {{Status::Unresolved}};
}
}  // namespace certified64::powergamma
