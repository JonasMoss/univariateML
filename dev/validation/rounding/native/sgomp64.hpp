// Conditional and zero-rich joint shifted Gompertz fits. See sgomp64.md.
#pragma once
#include "arb64.hpp"
#include <algorithm>
#include <vector>

namespace certified64::sgomp {
using Data = std::vector<double>;
enum class Held { Rate, Shape };

namespace detail {
using balls::Ball;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff) << 52;

inline double value(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}

inline bool valid(const Data& xs) {
  return !xs.empty() && std::all_of(xs.begin(),xs.end(),
      [](double x){return std::isfinite(x) && x>=0;});
}

// Sign of target minus the positive midpoint above word w.
// For rate, multiply the score by the positive cut.
inline std::optional<int> compare(const Data& xs, Held held, const Ball& fixed,
                                  const Ball& sum, Word w) {
  const Ball next=w+1==infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
  const Ball cut=(Ball::binary(value(w))+next)/2;
  const bool rate=held==Held::Shape;
  const Ball b=rate ? cut : fixed;
  const Ball eta=rate ? fixed : cut;
  const Ball baseline=rate ? xs.size()-b*sum : Ball(0);
  if (rate) {
    if (arb_is_zero(eta.raw())) return (baseline>0)-(baseline<0);
    // With positive exposure, the remaining terms sum to a strictly
    // positive number even when a tail is far below working precision.
    if (arb_is_nonnegative(baseline.raw())) return 1;
  }
  for (int bits : {160,384,1280,2560,4608}) {
    balls::Precision guard(bits);
    Ball score=baseline;
    for (double x:xs) {
      const Ball z=b*Ball::binary(x);
      const Ball v=balls::exp(-z), u=-balls::expm1(-z);
      const Ball d=1+eta*u;
      if (rate) score+=eta*z*v*(1+1/d);
      else score+=u/d-v;
    }
    if (score>0) return 1;
    if (score<0) return -1;
  }
  return {};
}
}  // namespace detail

inline Result<1> fit(const Data& xs, Held held, double fixed) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(fixed) || fixed<0 || (held==Held::Rate && !fixed))
    return {Status::Invalid};
  if (xs.size()>4096) return {Status::Unresolved};
  // A sum on the 2^-1074 grid takes at most 2110 bits here. Multiplying
  // by a cut adds at most 54 bits. The exact difference from n also fits.
  balls::Precision exact(4608);
  Ball sum;
  std::size_t zeros=0;
  for (double x:xs) {
    sum+=Ball::binary(x);
    zeros+=x==0;
  }
  if (held==Held::Shape && zeros==xs.size()) return {Status::Unbounded};
  if (held==Held::Rate && 2*zeros>=xs.size())
    return {Status::Certified,std::array<double,1>{0.}};
  const Ball h=Ball::binary(fixed);
  Word lo=0, hi=infinity;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const auto side=compare(xs,held,h,sum,w);
    if (!side) return {Status::Unresolved};
    if (*side>0 || (!*side && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==infinity) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{value(lo)},held==Held::Rate || lo!=0};
}

inline Result<2> joint(const Data& xs) {
  if (!detail::valid(xs)) return {Status::Invalid};
  if (xs.size()>4096) return {Status::Unresolved};
  if (std::all_of(xs.begin(),xs.end(),[&](double x){return x==xs.front();}))
    return {Status::Unbounded};
  const auto zeros=static_cast<std::size_t>(std::count(xs.begin(),xs.end(),0.));
  if (2*zeros<xs.size()) return {Status::Unresolved};
  const auto r=fit(xs,Held::Shape,0.);
  if (!r.coefficients) return {r.status};
  return {Status::Certified,std::array<double,2>{r.coefficients->front(),0.},r.in_domain};
}
}  // namespace certified64::sgomp
