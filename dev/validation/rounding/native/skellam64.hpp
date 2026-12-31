// Held-rate and single-magnitude Skellam fits. See skellam64.md.
#pragma once
#include "arb64.hpp"
#include <flint/arb_hypgeom.h>
#include <map>
#include <vector>

namespace certified64::skellam {
enum class Held { First, Second };
using Data = std::vector<std::int64_t>;

namespace detail {
using balls::Ball;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff)<<52;

inline double value(Word w) {
  double v;
  std::memcpy(&v,&w,sizeof v);
  return v;
}
inline Word magnitude(std::int64_t x) {
  return x<0 ? Word(0)-Word(x) : Word(x);
}

// Positive cut at each binary64 cell boundary. A maximum at zero
// automatically lies below the first such cut by strict concavity.
template<class Score>
Result<1> search(Score score) {
  Word lo=0, hi=infinity;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    int side=2;
    for (int bits : {160,384,1280,2560}) {
      balls::Precision guard(bits);
      const Ball next=w+1==infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
      const Ball s=score((Ball::binary(value(w))+next)/2);
      if (s>0) side=1;
      else if (s<0) side=-1;
      else if (arb_is_zero(s.raw())) side=0;
      if (side!=2) break;
    }
    if (side==2) return {Status::Unresolved};
    if (side>0 || (side==0 && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==infinity) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{value(lo)}};
}

// Expected number of unobserved pairs given the absolute difference k.
// r = sqrt(product of rates). Common exponential factors cancel.
inline Ball pairs(Word k, const Ball& r) {
  Ball a, b;
  arb_hypgeom_bessel_i_scaled(a.raw(),Ball(k).raw(),(2*r).raw(),balls::prec);
  arb_hypgeom_bessel_i_scaled(b.raw(),Ball(k+1).raw(),(2*r).raw(),balls::prec);
  return r*b/a;
}
} // namespace detail

inline Result<1> fit(const Data& xs, Held held, double fixed) {
  using namespace detail;
  if (xs.empty() || fixed<0 || !std::isfinite(fixed)) return {Status::Invalid};
  std::map<Word,Word> hist;
  balls::Precision exact(160);
  Ball positive;
  bool unsupported=false;
  for (auto x:xs) {
    const Word k=magnitude(x);
    if (held==Held::Second ? x>0 : x<0) positive+=k;
    else if (!fixed && x) return {Status::Invalid};
    if (fixed) {
      if (k>1024 || hist.size()>64) unsupported=true;
      else ++hist[k];
    }
  }
  if (unsupported || hist.size()>64) return {Status::Unresolved};
  return search([&](const Ball& t) {
    Ball s=positive-xs.size()*t;
    if (fixed) {
      const Ball r=balls::sqrt(Ball::binary(fixed)*t);
      for (const auto& [k,n]:hist) s+=n*pairs(k,r);
    }
    return s;
  });
}

// One common absolute count, arbitrary relative frequencies.
inline Result<2> joint(const Data& xs) {
  using namespace detail;
  if (xs.empty()) return {Status::Invalid};
  const Word k=magnitude(xs.front());
  Word pos=0;
  for (auto x:xs) {
    if (magnitude(x)!=k) return {Status::Unresolved};
    pos+=x>0;
  }
  const Word neg=xs.size()-pos;
  if (!pos || !neg) {
    balls::Precision exact(160);
    const auto v=balls::rounded(Ball(k));
    if (!v) return {Status::Unresolved};
    return {Status::Certified,std::array<double,2>{pos ? *v : 0.,neg ? *v : 0.}};
  }
  if (k>1024) return {Status::Unresolved};
  auto rate=[&](Word own, Word other) {
    return search([&](const Ball& t) {
      // Other rate = this rate minus the oriented empirical mean.
      const Ball shift=Ball(k)*(Ball(own)-other)/xs.size();
      const Ball u=t-shift;
      if (arb_le(u.raw(),Ball(0).raw())) return Ball(1);
      if (!(u>0)) {
        Ball unknown;
        arb_indeterminate(unknown.raw());
        return unknown;
      }
      return Ball(k)*own+xs.size()*(pairs(k,balls::sqrt(t*u))-t);
    });
  };
  const auto a=rate(pos,neg), b=pos==neg ? a : rate(neg,pos);
  if (!a.coefficients) return {a.status};
  if (!b.coefficients) return {b.status};
  return {Status::Certified,std::array<double,2>{a.coefficients->front(),b.coefficients->front()}};
}
} // namespace certified64::skellam
