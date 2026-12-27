// Bounded coefficient certification for one held Lomax parameter.
#pragma once
#include "kumar64.hpp"

namespace certified64::lomax {
enum class Hold { Lambda, Kappa };

namespace detail {
typedef std::uint64_t Word;
typedef counts::nb::Int Int;
typedef counts::nb::Rat Rat;
typedef counts::nb::Ratio Ratio;
constexpr Word infinity = kumar::detail::infinity;

inline Result<1> rounded(Word w) {
  if (w == infinity) return {Status::OutOfRange};
  return {Status::Certified, std::array<double,1>{kumar::detail::value(w)}, w != 0};
}

inline Rat rational(double x) {
  const auto d = exact::unpack(exact::bits(x));
  return Rat(Int(d.mantissa) << d.shift, Int(1) << 1074);
}

// kappa = n / sum log(1 + lambda*x). Form the arguments exactly,
// even when the product would underflow or overflow binary64.
template<bool reciprocal>
inline Result<1> shape(cppunivariate::span xs, const Rat& lambda) {
  for (unsigned bits = 96; bits <= 3072; bits *= 2) {
    counts::nb::Bounds sum{0, 0};
    for (double x : xs) {
      const auto b = counts::nb::log_bounds(1 + lambda*(reciprocal ? 1/rational(x) : rational(x)), bits);
      sum.lo += b.lo;
      sum.hi += b.hi;
    }
    const Int n = Int(xs.size()) << bits;
    const Word lo = kumar::detail::nearest(n, sum.hi);
    if (lo == infinity || (sum.lo > 0 && lo == kumar::detail::nearest(n, sum.lo)))
      return rounded(lo);
  }
  return {Status::Unresolved};
}

// Reciprocal 1/(1 + cut*x), where cut is the upper midpoint of w,
// (2*mantissa+1)*2^(shift-1075), including at the largest finite w.
template<bool reciprocal>
inline Ratio term(exact::Dyadic w, double x) {
  const auto d = exact::unpack(exact::bits(x));
  if constexpr (reciprocal) {
    // x/(x+cut) in units of 2^-1075.
    const Int p = Int(d.mantissa) << (d.shift+1);
    const Int q = Int(2*w.mantissa+1) << w.shift;
    return {p, p+q};
  }
  Int p = 1, q = Int(2*w.mantissa+1)*d.mantissa;
  const unsigned s = w.shift+d.shift;
  if (s < 2149) p <<= 2149-s;
  else q <<= s-2149;
  return {p, p+q};
}

template<bool reciprocal>
inline Ratio sum(exact::Dyadic w, const double* xs, std::size_t n) {
  if (n == 1) return term<reciprocal>(w, *xs);
  const auto a = sum<reciprocal>(w, xs, n/2);
  const auto b = sum<reciprocal>(w, xs+n/2, n-n/2);
  return {a.num*b.den + b.num*a.den, a.den*b.den};
}

// The score (1+kappa)*sum(1/(1+cut*x)) - n*kappa decreases strictly
// from n to -n*kappa. Bound the sum by flooring each term on a grid,
// then resolve any overlap, including equality, by exact product tree.
template<bool reciprocal>
inline int sign(exact::Dyadic w, cppunivariate::span xs, const Int& weight,
                const Int& target, unsigned bits) {
  Int lower = 0;
  for (double x : xs) {
    const auto t = term<reciprocal>(w, x);
    lower += (t.num << bits)/t.den;
  }
  const Int threshold = target << bits;
  if (weight*lower > threshold) return 1;
  if (weight*(lower+xs.size()) < threshold) return -1;
  const auto r = sum<reciprocal>(w, xs.data(), xs.size());
  const Int score = weight*r.num - target*r.den;
  return (score > 0) - (score < 0);
}

template<bool reciprocal>
inline Result<1> rate(cppunivariate::span xs, const Rat& kappa) {
  const Int weight = numerator(kappa)+denominator(kappa);
  const Int target = xs.size()*numerator(kappa);
  // Resolve distances near both 0 and 1 even for extreme kappa.
  const unsigned bits = 128 + boost::multiprecision::msb(weight);
  Word lo = 0, hi = infinity;
  while (lo < hi) {
    const Word mid = lo+(hi-lo)/2;
    const int s = sign<reciprocal>(exact::unpack(mid), xs, weight, target, bits);
    if (s > 0 || (s == 0 && (mid & 1))) lo = mid+1;
    else hi = mid;
  }
  return rounded(lo);
}

template<bool reciprocal>
inline Result<1> conditional(cppunivariate::span xs, Hold hold, double fixed) {
  const auto valid = [](double x) {
    const auto w = exact::bits(x);
    return w > 0 && w < detail::infinity;
  };
  if (xs.empty() || !valid(fixed)) return {Status::Invalid};
  for (double x : xs) if (!valid(x)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  const auto held = detail::rational(fixed);
  return hold == Hold::Lambda ? shape<reciprocal>(xs, held)
                              : rate<reciprocal>(xs, held);
}
}  // namespace detail

inline Result<1> fit(cppunivariate::span xs, Hold hold, double fixed) {
  return detail::conditional<false>(xs, hold, fixed);
}
}  // namespace certified64::lomax
