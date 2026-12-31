// Slash conditional fits and the balanced pair theorem. See slash64.md.
#pragma once
#include "arbsearch64.hpp"
#include <algorithm>
#include <vector>

namespace certified64::slash {
using Data=std::vector<double>;
namespace detail {
using namespace balls;
inline bool valid(const Data& xs) {
  return !xs.empty() && std::all_of(xs.begin(),xs.end(),[](double x){return std::isfinite(x);});
}
inline Result<1> scale_at(const Data& xs,const Ball& mu) {
  return arbsearch::search(true,[&](const Ball& s) {
    Ball sum;
    for (double x:xs) {
      const Ball z=(Ball::binary(x)-mu)/s;
      if (arb_is_zero(z.raw())) {sum-=1; continue;}
      const Ball t=z*z/2;
      if (t>4096) sum+=1+error(pow2(-5000));
      else sum+=1-2*t*exp(-t)/(-expm1(-t));
    }
    return sum;
  });
}
} // namespace detail

inline Result<1> scale(const Data& xs,double mu) {
  if (!detail::valid(xs) || !std::isfinite(mu)) return {Status::Invalid};
  const auto k=static_cast<std::size_t>(std::count(xs.begin(),xs.end(),mu));
  if (k>xs.size()-k) return {Status::Unbounded};
  if (k==xs.size()-k) return {Status::Unattained};
  if (xs.size()>128) return {Status::Unresolved};
  return detail::scale_at(xs,balls::Ball::binary(mu));
}

inline Result<1> location(Data xs,double sigma) {
  using namespace detail;
  if (!valid(xs) || !std::isfinite(sigma) || sigma<=0) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  std::sort(xs.begin(),xs.end());
  Precision exact(4608);
  const Ball l=Ball::binary(xs.front()), h=Ball::binary(xs.back()), s=Ball::binary(sigma);
  if (h-l>s) return {Status::Unresolved};
  const Ball mid=(h+l)/2;
  bool symmetric=true;
  for (std::size_t i=0;i<(xs.size()+1)/2;++i) {
    const Ball d=Ball::binary(xs[i])+Ball::binary(xs[xs.size()-1-i])-2*mid;
    if (!arb_is_zero(d.raw())) {symmetric=false; break;}
  }
  if (symmetric) return {Status::Certified,std::array<double,1>{*rounded(mid)}};
  return arbsearch::search(false,[&](const Ball& m) {
    if (arb_le(m.raw(),l.raw())) return Ball(1);
    if (arb_ge(m.raw(),h.raw())) return Ball(-1);
    Ball score;
    for (double x:xs) {
      const Ball z=(Ball::binary(x)-m)/s;
      if (arb_is_zero(z.raw())) continue;
      const Ball t=z*z/2;
      score+=(1-t/expm1(t))/z;
    }
    return score;
  });
}

inline Result<2> joint(const Data& xs) {
  using namespace detail;
  if (!valid(xs)) return {Status::Invalid};
  const auto [l,h]=std::minmax_element(xs.begin(),xs.end());
  const auto n=xs.size();
  if (std::count(xs.begin(),xs.end(),*l)>static_cast<std::ptrdiff_t>(n/2) ||
      std::count(xs.begin(),xs.end(),*h)>static_cast<std::ptrdiff_t>(n/2))
    return {Status::Unbounded};
  if (n>128 || n%2 || !std::all_of(xs.begin(),xs.end(),[&](double x){return x==*l || x==*h;}))
    return {Status::Unresolved};
  Precision exact(4608);
  const Ball m=(Ball::binary(*l)+Ball::binary(*h))/2;
  const auto s=scale_at(xs,m);
  if (!s.coefficients) return {s.status};
  return {Status::Certified,std::array<double,2>{*rounded(m),s.coefficients->front()},s.in_domain};
}
} // namespace certified64::slash
