// Azzalini skew-normal conditional fits. See sn64.md.
#pragma once
#include "arb64.hpp"
#include <flint/arb_hypgeom.h>
#include <algorithm>
#include <vector>

namespace certified64::sn {
using Data=std::vector<double>;
enum class Free { Xi, Omega, Alpha };

namespace detail {
using namespace balls;
using Word=std::uint64_t;
constexpr Word inf=Word(0x7ff)<<52;

inline bool valid(const Data& xs) {
  return !xs.empty() && std::all_of(xs.begin(),xs.end(),[](double x){return std::isfinite(x);});
}
inline double decode(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}
inline Ball mills(const Ball& t) {
  if (t>100) return error(pow2(-7000));
  // y < phi(-y)/Phi(-y) < y+1/y avoids a tiny denominator.
  if (-t>32) {
    // Expand the reciprocal ratio and bound the next remainder.
    const Ball q=1/(t*t);
    Ball term=1, sum=1;
    for (int j=1;j<=128;++j) {
      term*=-(2*j-1)*q;
      if (term.abs_upper()<pow2(-prec) || j==128)
        return -t/(sum+error(term.abs_upper()));
      sum+=term;
    }
  }
  Ball d;
  arb_hypgeom_erfc(d.raw(),(-t/sqrt(Ball(2))).raw(),prec);
  return sqrt(2/pi())*exp(-t*t/2)/d;
}

// Return the rounded target using score signs at signed cuts.
template<class F>
Result<1> search(bool positive,F score) {
  auto compare=[&](const Ball& c)->std::optional<int> {
    for (int bits:{160,384,1280,4608}) {
      Precision guard(bits);
      const Ball s=score(c);
      if (s>0) return 1;
      if (s<0) return -1;
      if (arb_is_zero(s.raw())) return 0;
    }
    return {};
  };
  const auto side=positive ? std::optional<int>(1) : compare(0);
  if (!side) return {Status::Unresolved};
  if (!*side) return {Status::Certified,std::array<double,1>{0.}};
  Word lo=0,hi=inf;
  Precision cuts(80);
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Ball next=w+1==inf ? pow2(1024) : Ball::binary(decode(w+1));
    const auto sign=compare(*side*(Ball::binary(decode(w))+next)/2);
    if (!sign) return {Status::Unresolved};
    if (*side * *sign>0 || (!*sign && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{*side<0 ? -decode(lo) : decode(lo)},!positive || lo!=0};
}

inline Ball sumsq(const Data& xs,const Ball& xi) {
  Ball squares;
  for (double x:xs) {
    const Ball d=Ball::binary(x)-xi;
    squares+=d*d;
  }
  return squares;
}

// If scale is free, use its real RMS value from the separated problem.
inline Result<1> shape(const Data& xs,double xi,std::optional<double> omega) {
  const auto [l,h]=std::minmax_element(xs.begin(),xs.end());
  if (*l==xi && *h==xi) return {omega ? Status::Multiple : Status::Unbounded};
  if (*l>=xi || *h<=xi) return {Status::Unattained};
  return search(false,[&](const Ball& cut) {
    const Ball m=Ball::binary(xi);
    const Ball s=omega ? Ball::binary(*omega) : sqrt(sumsq(xs,m)/xs.size());
    Ball score;
    for (double x:xs) {
      const Ball d=Ball::binary(x)-m;
      if (arb_is_zero(cut.raw())) score+=d;
      else score+=d*mills(cut*d/s);
    }
    return score;
  });
}
} // namespace detail

// The two holds follow (xi,omega,alpha), omitting the free coordinate.
inline Result<1> scalar(Free free,const Data& xs,double first,double second) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(first) || !std::isfinite(second) ||
      (free==Free::Xi && first<=0) || (free==Free::Alpha && second<=0))
    return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  if (free==Free::Alpha) return shape(xs,first,second);
  const bool scale=free==Free::Omega;
  if (scale && std::all_of(xs.begin(),xs.end(),[&](double v){return v==first;}))
    return {Status::Unbounded};
  const Ball h=Ball::binary(first), a=Ball::binary(second);
  return search(scale,[&](const Ball& cut) {
    const Ball m=scale ? h : cut, s=scale ? cut : h;
    Ball score;
    for (double x:xs) {
      const Ball d=Ball::binary(x)-m;
      score+=scale ? d*d-s*s : d;
    }
    if (!second) return score;
    if (!scale && arb_is_zero(score.raw())) return -a;
    for (double x:xs) {
      const Ball d=Ball::binary(x)-m;
      const Ball term=s*a*mills(a*d/s);
      score-=scale ? d*term : term;
    }
    return score;
  });
}

inline Result<2> held_xi(const Data& xs,double xi) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(xi)) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  const auto a=shape(xs,xi,{});
  if (!a.coefficients) return {a.status};
  const auto s=scalar(Free::Omega,xs,xi,0.);
  if (!s.coefficients) return {s.status};
  return {Status::Certified,std::array<double,2>{s.coefficients->front(),a.coefficients->front()},s.in_domain};
}

// z = u + b*y, y in [0,1]. Strict concavity in these coordinates.
inline Result<2> held_alpha(const Data& xs,double alpha) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(alpha)) return {Status::Invalid};
  const auto [low,high]=std::minmax_element(xs.begin(),xs.end());
  if (*low==*high) return {Status::Unbounded};
  if (xs.size()>128) return {Status::Unresolved};
  if (!alpha) {
    const auto m=scalar(Free::Xi,xs,1.,0.);
    if (!m.coefficients) return {m.status};
    const auto s=search(true,[&](const Ball& cut) {
      Ball sum;
      for (double x:xs) sum+=Ball::binary(x);
      const Ball n=xs.size();
      return n*sumsq(xs,0)-sum*sum-n*n*cut*cut;
    });
    if (!s.coefficients) return {s.status};
    return {Status::Certified,std::array<double,2>{m.coefficients->front(),s.coefficients->front()},s.in_domain};
  }
  const Ball a=Ball::binary(alpha), l=Ball::binary(*low), h=Ball::binary(*high);
  for (int bits:{160,384,1280,4608}) {
    Precision guard(bits);
    const Ball range=h-l;
    std::vector<Ball> y;
    for (double x:xs) y.push_back((Ball::binary(x)-l)/range);
    const auto evaluate=[&](const Ball& u,const Ball& b)->std::optional<Derivatives> {
      if (!(b>0)) return {};
      Derivatives v{};
      v.h=xs.size()/b;
      v.r=xs.size()/(b*b);
      for (const Ball& t:y) {
        const Ball z=u+b*t, r=mills(a*z);
        const Ball g=a*r-z, p=1+a*a*r*(r+a*z);
        v.g+=g; v.h+=t*g;
        v.p+=p; v.q+=t*p; v.r+=t*t*p;
      }
      return v;
    };
    Ball b=2,u=alpha>1 ? 0 : alpha < -1 ? -2 : -1;
    for (int i=0;i<96;++i) {
      std::optional<std::pair<Ball,Ball>> box;
      const bool more=step(evaluate,u,b,box);
      if (box && box->second>0) {
        const Ball s=range/box->second;
        const Ball m=l-s*box->first;
        const Ball limit=pow2(1024)-pow2(970);
        if (arb_ge(abs(m).raw(),limit.raw()) || arb_ge(s.raw(),limit.raw()))
          return {Status::OutOfRange};
        const auto xi=rounded(m), omega=rounded(s);
        if (xi && omega)
          return {Status::Certified,std::array<double,2>{*xi,*omega},*omega>0};
      }
      if (!more) break;
    }
  }
  return {Status::Unresolved};
}
} // namespace certified64::sn
