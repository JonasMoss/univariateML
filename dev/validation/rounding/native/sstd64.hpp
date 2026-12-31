// Fixed-shape standardized skew Student. See sstd64.md for certificates.
#pragma once
#include "arb64.hpp"
#include <algorithm>
#include <vector>

namespace certified64::sstd {
using Data=std::vector<double>;
enum class Free { Mean, SD, Both };
struct Fit {
  Status status;
  // Only free coefficients, in public order. For a tied mean, both words.
  Data words{};
  bool in_domain=false;
};

namespace detail {
using namespace balls;

struct Model {
  Ball df, skew, shift, norm, left, right;
  Model(double nu,double xi):df(Ball::binary(nu)),skew(Ball::binary(xi)) {
    const Ball gap=df-2;
    left=gap/(skew*skew);
    right=gap*skew*skew;
    norm=1;
    if (xi==1) return;
    Ball a,b;
    arb_gamma(a.raw(),((df-1)/2).raw(),prec);
    arb_gamma(b.raw(),(df/2).raw(),prec);
    const Ball moment=a/b*sqrt(gap/pi()), delta=skew-1/skew;
    shift=moment*delta;
    norm=sqrt(1+(1-moment*moment)*delta*delta);
  }
  Ball width(const Ball& z) const {
    if (arb_equal(left.raw(),right.raw()) || z>0) return right;
    if (z<0) return left;
    Ball hull;
    arb_union(hull.raw(),left.raw(),right.raw(),prec);
    return hull;
  }
};

inline Fit pack(const Ball& x,std::optional<Ball> y={},bool tie=false,bool scale=false) {
  const auto overflow=pow2(1024)-pow2(970);
  if (arb_ge(abs(x).raw(),overflow.raw()) || (y && arb_ge(abs(*y).raw(),overflow.raw())))
    return {Status::OutOfRange};
  const auto a=rounded(x);
  if (!a) return {Status::Unresolved};
  if (!y) return {Status::Certified,{*a},!scale || *a>0};
  const auto b=rounded(*y);
  if (!b) return {Status::Unresolved};
  return {tie ? Status::Multiple : Status::Certified,{*a,*b},tie || *b>0};
}

inline Fit joint(const Data& xs,const Model& m,const Ball& lo,const Ball& span) {
  std::vector<Ball> ys;
  for (double x:xs) ys.push_back((Ball::binary(x)-lo)/span);
  auto score=[&](const Ball& u,const Ball& b)->std::optional<Derivatives>{
    if (!(b>0)) return {};
    Derivatives d{};
    d.h=xs.size()/b;
    d.r=xs.size()/(b*b);
    for (const Ball& y:ys) {
      const Ball z=u+b*y, c=m.width(z), den=c+z*z;
      const Ball g=-(m.df+1)*z/den, p=(m.df+1)*(c-z*z)/(den*den);
      d.g+=g;
      d.h+=y*g;
      d.p+=p;
      d.q+=y*p;
      d.r+=y*y*p;
    }
    return d;
  };
  Ball b=(sqrt((m.df-2)/m.df)*(m.skew+1/m.skew)).mid();
  Ball u=(-b/(1+m.skew*m.skew)).mid();
  for (int i=0;i<100;++i) {
    std::optional<std::pair<Ball,Ball>> box;
    const bool more=step(score,u,b,box);
    if (box && box->second>0) {
      const Ball unit=span/box->second;
      auto fit=pack(lo+(m.shift-box->first)*unit,m.norm*unit);
      if (fit.status!=Status::Unresolved) return fit;
    }
    if (!more) break;
  }
  return {Status::Unresolved};
}

inline Fit scalar(const Data& xs,const Model& m,bool mean,const Ball& held) {
  using Word=std::uint64_t;
  constexpr Word inf=Word(0x7ff)<<52;
  auto decode=[](Word w) {
    double x;
    std::memcpy(&x,&w,sizeof x);
    return x;
  };
  auto compare=[&](const Ball& cut)->std::optional<int> {
    const Ball mu=mean ? cut : held, sd=mean ? held : cut;
    Ball total=mean ? 0 : -Ball(xs.size());
    for (double x:xs) {
      const Ball r=(Ball::binary(x)-mu)*m.norm/sd, z=r+m.shift;
      const Ball g=z/(m.width(z)+z*z);
      total+=mean ? g : (m.df+1)*g*r;
    }
    if (total>0) return 1;
    if (total<0) return -1;
    if (arb_is_zero(total.raw())) return 0;
    return {};
  };
  const auto side=mean ? compare(0) : std::optional<int>(1);
  if (!side) return {Status::Unresolved};
  if (!*side) return {Status::Certified,{0},true};
  Word lo=0,hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Ball next=w+1==inf ? pow2(1024) : Ball::binary(decode(w+1));
    const auto sign=compare(*side*(Ball::binary(decode(w))+next)/2);
    if (!sign) return {Status::Unresolved};
    if (*sign * *side>0 || (!*sign && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,{*side<0 ? -decode(lo) : decode(lo)},mean || lo>0};
}
} // namespace detail

inline Fit fit(const Data& xs,Free free,double nu,double xi,double held=0) {
  using namespace detail;
  if (xs.empty() || !std::isfinite(nu) || nu<=2 || !std::isfinite(xi) || xi<=0 ||
      (free!=Free::Both && !std::isfinite(held)) || (free==Free::Mean && held<=0))
    return {Status::Invalid};
  for (double x:xs) if (!std::isfinite(x)) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  const auto [l,h]=std::minmax_element(xs.begin(),xs.end());
  const auto n=xs.size();
  const std::size_t nl=std::count(xs.begin(),xs.end(),*l), nh=std::count(xs.begin(),xs.end(),*h);
  const Ball lo=Ball::binary(*l),hi=Ball::binary(*h),v=Ball::binary(held);
  Precision exact(4608);
  const Ball df=Ball::binary(nu);
  if (free==Free::Both) {
    if (*l==*h) return {Status::Unbounded};
    if ((df+1)*std::min(nl,nh)<2*n) return {Status::Unresolved};
  }
  if (free==Free::SD) {
    const std::size_t matches=std::count(xs.begin(),xs.end(),held);
    const Ball limit=(df+1)*(n-matches)-n;
    if (limit<0) return {Status::Unbounded};
    if (arb_is_zero(limit.raw())) return {xi==1 ? Status::Unattained : Status::Unresolved};
  }
  if (free==Free::Mean && xi==1 && nl==nh && nl+nh==n) {
    const Ball mid=(lo+hi)/2,half=(hi-lo)/2;
    const Ball d=half*half-v*v*(df-2);
    if (arb_is_nonpositive(d.raw())) return pack(mid);
    if (d>0) return pack(mid-sqrt(d),mid+sqrt(d),true);
    return {Status::Unresolved};
  }
  for (int bits:{160,384,1280,4608}) {
    Precision guard(bits);
    Model m(nu,xi);
    if (!(m.norm>0)) continue;
    const Ball span=hi-lo;
    if (free==Free::Mean) {
      const Ball z=span*m.norm/v;
      if (!(z*z<m.left && z*z<m.right)) continue;
    } else if (free==Free::SD && xi!=1) {
      const Ball offset=abs(m.shift)/sqrt(xi>1 ? m.right : m.left);
      if (!(n*(2/(df+1)+offset)<1)) continue;
    }
    const auto r=free==Free::Both ? joint(xs,m,lo,span) : scalar(xs,m,free==Free::Mean,v);
    if (r.status!=Status::Unresolved) return r;
  }
  return {Status::Unresolved};
}
} // namespace certified64::sstd
