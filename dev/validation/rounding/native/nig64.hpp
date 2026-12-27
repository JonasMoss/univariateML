// NIG shape and tilt with scale and location fixed. See nig64.md.
#pragma once
#include "arbsearch64.hpp"
#include <flint/arb_hypgeom.h>
#include <algorithm>
#include <vector>

namespace certified64::nig {
using Data=std::vector<double>;
namespace detail {
using namespace balls;
inline bool valid(const Data& xs,double delta,double mu) {
  return !xs.empty() && std::isfinite(delta) && delta>0 && std::isfinite(mu) &&
         std::all_of(xs.begin(),xs.end(),[](double x){return std::isfinite(x);});
}
struct Profile {
  Ball sum, nd;
  std::vector<Ball> squares;
  Profile(const Data& xs,double delta,double mu) {
    Precision exact(4608);
    const Ball d=Ball::binary(delta);
    nd=xs.size()*d;
    for (double x:xs) {
      const Ball y=Ball::binary(x)-Ball::binary(mu);
      sum+=y;
      squares.push_back(d*d+y*y);
    }
  }
  Ball radius() const {return sqrt(nd*nd+sum*sum);}
  Ball penalty(const Ball& a) const {
    Ball total;
    for (const auto& square:squares) {
      const Ball q=sqrt(square), z=a*q;
      Ball k0,k1;
      arb_hypgeom_bessel_k_scaled(k0.raw(),Ball(0).raw(),z.raw(),prec);
      arb_hypgeom_bessel_k_scaled(k1.raw(),Ball(1).raw(),z.raw(),prec);
      total+=q*k0/k1;
    }
    return total;
  }
};
} // namespace detail

inline Result<1> tilt(const Data& xs,double alpha,double delta,double mu) {
  using namespace detail;
  if (!valid(xs,delta,mu) || !(alpha>0 && std::isfinite(alpha))) return {Status::Invalid};
  Precision exact(4608);
  Ball sum;
  for (double x:xs) sum+=Ball::binary(x)-Ball::binary(mu);
  const Ball nd=xs.size()*Ball::binary(delta), a=Ball::binary(alpha);
  const Ball den=nd*nd+sum*sum;
  auto r=arbsearch::search(false,[&](const Ball& cut) {
    if (arb_is_zero(cut.raw())) return sum;
    const Ball v=a*a*sum*sum-cut*cut*den;
    return sum<0 ? -v : v;
  });
  if (r.coefficients) r.in_domain=std::abs(r.coefficients->front())<alpha;
  return r;
}

inline Result<1> shape(const Data& xs,double beta,double delta,double mu) {
  using namespace detail;
  if (!valid(xs,delta,mu) || !std::isfinite(beta)) return {Status::Invalid};
  if (std::all_of(xs.begin(),xs.end(),[&](double x){return x==mu;}))
    return {Status::Unbounded};
  if (xs.size()>64) return {Status::Unresolved};
  const Profile p(xs,delta,mu);
  const Ball b=Ball::binary(std::abs(beta));
  auto r=arbsearch::search(true,[&](const Ball& a) {
    if (!(a>b)) return Ball(1);
    return p.nd*a/sqrt((a-b)*(a+b))-p.penalty(a);
  });
  if (r.coefficients) r.in_domain=r.coefficients->front()>std::abs(beta);
  return r;
}

inline Result<2> joint(const Data& xs,double delta,double mu) {
  using namespace detail;
  if (!valid(xs,delta,mu)) return {Status::Invalid};
  if (std::all_of(xs.begin(),xs.end(),[&](double x){return x==xs.front();}))
    return {Status::Unbounded};
  if (xs.size()>64) return {Status::Unresolved};
  const Profile p(xs,delta,mu);
  const auto a=arbsearch::search(true,[&](const Ball& cut) {
    return p.radius()-p.penalty(cut);
  });
  if (!a.coefficients) return {a.status};
  // Transform the tilt cut to a shape cut before evaluating the score.
  const auto b=arbsearch::search(false,[&](const Ball& cut) {
    if (arb_is_zero(cut.raw())) return p.sum;
    const Ball R=p.radius(), z=R-p.penalty(cut*R/p.sum);
    return p.sum<0 ? -z : z;
  });
  if (!b.coefficients) return {b.status};
  const double x=a.coefficients->front(), y=b.coefficients->front();
  return {Status::Certified,std::array<double,2>{x,y},x>std::abs(y)};
}
} // namespace certified64::nig
