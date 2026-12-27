// Pareto II with fixed threshold and either shape or scale held.
#pragma once
#include "lomax64.hpp"
#include <vector>

namespace certified64::pareto2 {
enum class Hold { Scale, Shape };
namespace detail {
using counts::nb::Int;
using counts::nb::Rat;
using counts::nb::Ratio;
using exact::Word;
using lomax::detail::rounded;
using kumar::detail::infinity;

// Signed observations in units of 2^-1074.
inline Int units(double x) {
  const auto d = exact::unpack(exact::bits(x));
  Int v = Int(d.mantissa) << d.shift;
  return std::signbit(x) ? -v : v;
}

inline Result<1> shape(const std::vector<Int>& y, const Int& scale, std::size_t n) {
  if (y.empty()) return {Status::Unbounded};
  for (unsigned bits=96; bits<=3072; bits*=2) {
    Int lo=0, hi=0;
    for (const auto& t : y) {
      const auto z = counts::nb::log_bounds(Rat(scale+t,scale),bits);
      lo += z.lo;
      hi += z.hi;
    }
    if (hi <= 0) continue;
    const Int num = Int(n) << bits;
    const Word a = kumar::detail::nearest(num,hi);
    if (a == infinity || (lo > 0 && a == kumar::detail::nearest(num,lo)))
      return rounded(a);
  }
  return {Status::Unresolved};
}

inline Ratio sum(const Int* y, std::size_t n, const Int& cut) {
  if (n == 1) return {2*y[0],2*y[0]+cut};
  const auto a = sum(y,n/2,cut), b = sum(y+n/2,n-n/2,cut);
  return {a.num*b.den+b.num*a.den,a.den*b.den};
}

inline Result<1> scale(const std::vector<Int>& y, const Rat& k, std::size_t n) {
  const Int weight = numerator(k)+denominator(k), target = n*denominator(k);
  // Limit of the log-scale score as scale approaches zero.
  if (weight*y.size() < target) return {Status::Unbounded};
  if (weight*y.size() == target) return {Status::Unattained};
  const unsigned bits = 128 + boost::multiprecision::msb(weight);
  const Int threshold = target << bits;
  const auto sign = [&](Word w) {
    const auto d = exact::unpack(w);
    const Int cut = Int(2*d.mantissa+1) << d.shift;
    Int lo = 0;
    for (const auto& t : y) lo += (t << (bits+1))/(2*t+cut);
    if (weight*lo > threshold) return 1;
    if (weight*(lo+y.size()) <= threshold) return -1;
    const auto r = sum(y.data(),y.size(),cut);
    const Int delta = weight*r.num-target*r.den;
    return (delta > 0)-(delta < 0);
  };
  Word lo=0, hi=infinity;
  while (lo < hi) {
    const Word w = lo+(hi-lo)/2;
    const int s = sign(w);
    if (s > 0 || (s == 0 && (w & 1))) lo = w+1;
    else hi = w;
  }
  return rounded(lo);
}
}  // namespace detail

inline Result<1> fit(cppunivariate::span xs, double threshold, Hold hold, double fixed) {
  if (xs.empty() || !std::isfinite(threshold) || !std::isfinite(fixed) || !(fixed > 0))
    return {Status::Invalid};
  for (double x : xs)
    if (!std::isfinite(x) || x < threshold) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  const auto m = detail::units(threshold);
  std::vector<detail::Int> y;
  for (double x : xs) if (x > threshold) y.push_back(detail::units(x)-m);
  return hold == Hold::Scale ? detail::shape(y,detail::units(fixed),xs.size())
                             : detail::scale(y,lomax::detail::rational(fixed),xs.size());
}
}  // namespace certified64::pareto2
