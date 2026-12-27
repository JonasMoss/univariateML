// Bhattacharjee conditional fits. See bhatt64.md.
#pragma once
#include "arb64.hpp"
#include <flint/arb_hypgeom.h>
#include <algorithm>
#include <vector>

namespace certified64::bhatt {
using Data=std::vector<double>;
enum class Free { Mu, Sigma, Width };
namespace detail {
using namespace balls;
using Word=std::uint64_t;
constexpr Word inf=Word(0x7ff)<<52;

inline bool valid(const Data& x) {
  return !x.empty() && std::all_of(x.begin(),x.end(),[](double d){return std::isfinite(d);});
}

struct Sample {
  std::vector<Ball> x;
  Ball lo,hi,sum,squares,n;
  explicit Sample(Data data):n(data.size()) {
    std::sort(data.begin(),data.end());
    for (double v:data) {
      const auto z=Ball::binary(v);
      x.push_back(z);
      sum+=z;
      squares+=z*z;
    }
    lo=x.front();
    hi=x.back();
  }
  bool symmetric() const {
    for (std::size_t i=0;i<x.size();++i)
      if (!arb_is_zero((x[i]+x[x.size()-1-i]-lo-hi).raw())) return false;
    return true;
  }
};

inline double value(Word w) {
  double v;
  std::memcpy(&v,&w,sizeof v);
  return v;
}

template<class F>
Result<1> search(bool positive,F compare) {
  auto sign=[&](const Ball& cut)->std::optional<int> {
    for (int bits:{160,384,1280,4608}) {
      Precision guard(bits);
      const Ball v=compare(cut);
      if (v>0) return 1;
      if (v<0) return -1;
      if (arb_is_zero(v.raw())) return 0;
    }
    return {};
  };
  const auto side=positive ? std::optional<int>(1) : sign(0);
  if (!side) return {Status::Unresolved};
  if (!*side) return {Status::Certified,std::array<double,1>{0.}};
  Word lo=0,hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Ball next=w+1==inf ? pow2(1024) : Ball::binary(value(w+1));
    const auto z=sign(*side*(Ball::binary(value(w))+next)/2);
    if (!z) return {Status::Unresolved};
    if (*z * *side>0 || (!*z && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{*side<0 ? -value(lo) : value(lo)},!positive || lo!=0};
}

inline Result<1> mean(const Sample& d) {
  return search(false,[&](const Ball& c){return d.sum-d.n*c;});
}
inline Result<1> rms(const Ball& num,const Ball& den) {
  if (arb_is_zero(num.raw())) return {Status::Unbounded};
  return search(true,[&](const Ball& c){return num-den*c*c;});
}

inline Ball upper_tail(const Ball& z) {
  Ball v;
  arb_hypgeom_erfc(v.raw(),(z/sqrt(Ball(2))).raw(),prec);
  return v/2;
}

// Endpoint densities divided by probability of the interval.
inline std::pair<Ball,Ball> ratios(const Ball& l,const Ball& r) {
  const Ball mass=r<0 ? upper_tail(-r)-upper_tail(-l) : upper_tail(l)-upper_tail(r);
  const Ball norm=sqrt(2*pi())*mass;
  return {exp(-l*l/2)/norm,exp(-r*r/2)/norm};
}

inline Result<1> sigma(const Sample& d,const Ball& m,const Ball& a) {
  const Ball gap=(abs(d.hi-m)>abs(d.lo-m) ? abs(d.hi-m) : abs(d.lo-m))-a;
  if (arb_is_zero(a.raw())) return rms(d.squares-2*m*d.sum+d.n*m*m,d.n);
  if (!(gap>0)) return {Status::Unattained};
  return search(true,[&](const Ball& s) {
    if (gap*gap>d.n*s*s) return Ball(1);
    Ball score;
    for (const auto& x:d.x) {
      const Ball l=(x-m-a)/s, r=(x-m+a)/s;
      const auto [p,q]=ratios(l,r);
      score+=l*p-r*q;
    }
    return score;
  });
}

inline Result<1> mu(const Sample& d,const Ball& s,const Ball& a) {
  if (arb_is_zero(a.raw()) || d.symmetric()) return mean(d);
  return search(false,[&](const Ball& m) {
    if (arb_le(m.raw(),d.lo.raw())) return Ball(1);
    if (arb_ge(m.raw(),d.hi.raw())) return Ball(-1);
    Ball score;
    for (const auto& x:d.x) {
      const auto [p,q]=ratios((x-m-a)/s,(x-m+a)/s);
      score+=p-q;
    }
    return score;
  });
}

inline Result<2> pair(Result<1> first, Result<1> second) {
  if (!first.coefficients) return {first.status};
  if (!second.coefficients) return {second.status};
  return {Status::Certified,std::array<double,2>{first.coefficients->front(),
          second.coefficients->front()},first.in_domain && second.in_domain};
}
} // namespace detail

// Remaining holds in public order (mu, sigma, a), skipping the free one.
inline Result<1> fit(const Data& xs,Free free,double first,double second) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(first) || !std::isfinite(second) ||
      (free==Free::Mu && first<=0) || second<0 || (free==Free::Width && second==0))
    return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  Precision exact(4608);
  const Sample d(xs);
  const Ball u=Ball::binary(first),v=Ball::binary(second);
  if (free==Free::Mu) return mu(d,u,v);
  if (free==Free::Sigma) return sigma(d,u,v);
  if (d.squares-2*u*d.sum+d.n*u*u>d.n*v*v) return {Status::Unresolved};
  return {Status::Certified,std::array<double,1>{0.}};
}

// Normal-domination region at fixed Gaussian scale.
inline Result<2> held_sigma(const Data& xs,double sigma) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(sigma) || sigma<=0) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  Precision exact(4608);
  const Sample d(xs);
  const Ball s=Ball::binary(sigma);
  if (d.n*d.squares-d.sum*d.sum>d.n*d.n*s*s) return {Status::Unresolved};
  return pair(mean(d),{Status::Certified,std::array<double,1>{0.}});
}

inline Result<2> held_width(const Data& xs,double width) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(width) || width<0) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  Precision exact(4608);
  const Sample d(xs);
  const Ball a=Ball::binary(width), range=d.hi-d.lo;
  if (width==0) return pair(mean(d),rms(d.n*d.squares-d.sum*d.sum,d.n*d.n));
  if (!(range>2*a)) return {Status::Unattained};
  if (d.symmetric()) return pair(mean(d),sigma(d,(d.hi+d.lo)/2,a));
  for (int bits:{160,384,1280}) {
    Precision guard(bits);
    const Ball w=a/range;
    std::vector<Ball> y;
    for (const auto& x:d.x) y.push_back((x-d.lo)/range);
    auto evaluate=[&](const Ball& u,const Ball& b)->std::optional<Derivatives> {
      if (!(b>0)) return {};
      Derivatives z{};
      for (const auto& t:y) {
        const Ball L=t-w, R=t+w, l=u+b*L, r=u+b*R;
        const auto [p,q]=ratios(l,r);
        const Ball g=q-p,h=R*q-L*p;
        z.g+=g; z.h+=h;
        z.p+=g*g+r*q-l*p;
        z.q+=g*h+r*q*R-l*p*L;
        z.r+=h*h+r*q*R*R-l*p*L*L;
      }
      return z;
    };
    Ball u=-1,b=2;
    for (int i=0;i<96;++i) {
      std::optional<std::pair<Ball,Ball>> box;
      const bool more=step(evaluate,u,b,box);
      if (box && box->second>0) {
        const Ball s=range/box->second,m=d.lo-s*box->first;
        if (arb_ge(s.raw(),(pow2(1024)-pow2(970)).raw())) return {Status::OutOfRange};
        const auto x=rounded(m),v=rounded(s);
        if (x && v) return {Status::Certified,std::array<double,2>{*x,*v},*v>0};
      }
      if (!more) break;
    }
  }
  return {Status::Unresolved};
}
} // namespace certified64::bhatt
