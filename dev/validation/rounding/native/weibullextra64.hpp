// Fixed-exponent and single-free fits for two Weibull extensions.
#pragma once
#include "arb64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <vector>

namespace certified64::weibullextra {
enum class Law { Exponentiated, PowerGeneralized };
enum class Free { Scale, Shape, Exponent };
using Data = std::vector<double>;

namespace detail {
using namespace balls;
using Word = std::uint64_t;
constexpr Word inf = Word(0x7ff)<<52;
inline double decode(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}
inline bool positive(double v) {return v>0 && std::isfinite(v);}
inline bool valid(const Data& xs) {
  return !xs.empty() && std::all_of(xs.begin(),xs.end(),positive);
}

struct Kernel { Ball score, curvature; };
// First derivative and negative second derivative in z=b*log(x/a).
inline Kernel kernel(Law law, const Ball& z, const Ball& c) {
  const Ball t=exp(z);
  if (arb_equal_si(c.raw(),1)) return {1-t,t};
  if (law==Law::PowerGeneralized) {
    const Ball p=t/(1+t), u=expm1(c*log1p(t));
    return {1/(1+t)-c*p*u, p/(1+t)*(1+c*u)+c*c*p*p*(1+u)};
  }
  // Bound h in (0,1) instead of evaluating a double exponential at huge t.
  const Ball h=t>4096 ? error(pow2(-5000)) : t*exp(-t)/(-expm1(-t));
  return {1-t+(c-1)*h,t+(c-1)*h*(t+h-1)};
}

inline Ball exponent_score(Law law,const Ball& z,const Ball& c) {
  const Ball t=exp(z);
  if (law==Law::PowerGeneralized) {
    const Ball v=c*log1p(t);
    return 1-v*expm1(v);
  }
  const Ball L=t>1024 ? error(pow2(-1200)) :
               t>1 ? log1p(-exp(-t)) : log(-expm1(-t));
  return 1+c*L;
}

// Exact scale comparisons at integer powers, including midpoint ties.
inline std::optional<int> rational(Law law,const Data& xs,double b,double c,Word w) {
  if (b>8 || c>8 || b!=std::floor(b) || c!=std::floor(c) ||
      (law==Law::Exponentiated && c!=1) || xs.size()>32) return {};
  using Q=boost::multiprecision::cpp_rational;
  using I=boost::multiprecision::cpp_int;
  const Q next=w+1==inf ? Q(I(1)<<1024) : Q(decode(w+1));
  const Q a=(Q(decode(w))+next)/2;
  Q score=0;
  for (double x:xs) {
    const Q ratio=Q(x)/a;
    Q t=1;
    for (int i=0;i<b;++i) t*=ratio;
    if (c==1) score+=t-1;
    else {
      Q u=1;
      for (int i=0;i<c;++i) u*=1+t;
      score+=(Q(c)*t*(u-1)-1)/(1+t);
    }
  }
  return (score>0)-(score<0);
}
} // namespace detail

// The two holds follow (scale, shape, exponent), omitting the free one.
inline Result<1> scalar(Law law,Free free,const Data& xs,double first,double second) {
  using namespace detail;
  if (!valid(xs) || !positive(first) || !positive(second)) return {Status::Invalid};
  if (free==Free::Shape && std::all_of(xs.begin(),xs.end(),[&](double x){return x==first;}))
    return {Status::Unbounded};
  if (xs.size()>128) return {Status::Unresolved};
  Word lo=0,hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    std::optional<int> sign;
    for (int bits:{160,384,1280,4608}) {
      Precision guard(bits);
      const Ball next=w+1==inf ? pow2(1024) : Ball::binary(decode(w+1));
      const Ball cut=(Ball::binary(decode(w))+next)/2;
      const Ball a=free==Free::Scale ? cut : Ball::binary(first);
      const Ball b=free==Free::Shape ? cut : Ball::binary(free==Free::Scale ? first : second);
      const Ball c=free==Free::Exponent ? cut : Ball::binary(second);
      Ball total;
      for (double x:xs) {
        const Ball z=b*log(Ball::binary(x)/a);
        if (free==Free::Exponent) total+=exponent_score(law,z,c);
        else {
          const Ball d=kernel(law,z,c).score;
          total+=free==Free::Shape ? 1+z*d : -d;
        }
      }
      if (total>0) sign=1;
      else if (total<0) sign=-1;
      else if (arb_is_zero(total.raw())) sign=0;
      else if (bits==384 && free==Free::Scale) sign=rational(law,xs,first,second,w);
      if (sign) break;
    }
    if (!sign) return {Status::Unresolved};
    if (*sign>0 || (!*sign && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{decode(lo)},lo!=0};
}

inline Result<2> joint(Law law,const Data& xs,double exponent) {
  using namespace detail;
  if (!valid(xs) || !positive(exponent)) return {Status::Invalid};
  const auto [low,high]=std::minmax_element(xs.begin(),xs.end());
  if (*low==*high) return {Status::Unbounded};
  if (xs.size()>128) return {Status::Unresolved};
  const Ball anchor=Ball::binary(*high), c=Ball::binary(exponent);
  for (int bits:{160,384,1280}) {
    Precision guard(bits);
    std::vector<Ball> logs;
    for (double x:xs) logs.push_back(log(Ball::binary(x)/anchor));
    const auto evaluate=[&](const Ball& u,const Ball& b)->std::optional<Derivatives> {
      if (!(b>0)) return {};
      Derivatives d{};
      d.h=xs.size()/b;
      d.r=xs.size()/(b*b);
      for (const auto& l:logs) {
        const auto [g,p]=kernel(law,u+b*l,c);
        d.g+=g; d.h+=g*l;
        d.p+=p; d.q+=p*l; d.r+=p*l*l;
      }
      return d;
    };
    Ball b=(2/log(anchor/Ball::binary(*low))).mid();
    Ball u=law==Law::PowerGeneralized ? (-log(c)).mid() : log(log1p(c)).mid();
    for (int i=0;i<100;++i) {
      std::optional<std::pair<Ball,Ball>> box;
      const bool more=step(evaluate,u,b,box);
      if (box && box->second>0) {
        const Ball scale=anchor*exp(-box->first/box->second);
        if (arb_ge(scale.raw(),(pow2(1024)-pow2(970)).raw()) ||
            arb_ge(box->second.raw(),(pow2(1024)-pow2(970)).raw()))
          return {Status::OutOfRange};
        const auto a=rounded(scale), shape=rounded(box->second);
        if (a && shape) return {Status::Certified,std::array<double,2>{*a,*shape},*a>0 && *shape>0};
      }
      if (!more) break;
    }
  }
  return {Status::Unresolved};
}
} // namespace certified64::weibullextra
