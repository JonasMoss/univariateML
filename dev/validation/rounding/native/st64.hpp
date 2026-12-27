// Conditional Azzalini skew-t pilots. See st64.md for the outer-tail proof.
#pragma once
#include "arb64.hpp"
#include "rational64.hpp"
#include <flint/arb_hypgeom.h>

namespace certified64::st {
using Data = std::vector<double>;
namespace detail {
using namespace balls;
inline bool valid(const Data& x,double xi,double nu) {
  return !x.empty() && std::isfinite(xi) && std::isfinite(nu) && nu>0 &&
    std::all_of(x.begin(),x.end(),[](double v){ return std::isfinite(v); });
}
inline bool paired(Data x,double xi) {
  std::sort(x.begin(),x.end());
  Precision guard(4608);
  for (std::size_t j=0;j<(x.size()+1)/2;++j) {
    const Ball s=Ball::binary(x[j])+Ball::binary(x[x.size()-1-j])-2*Ball::binary(xi);
    if (!arb_is_zero(s.raw())) return false;
  }
  return true;
}
inline Ball hull(const Ball& a,const Ball& b) {
  Ball r;
  arb_union(r.raw(),a.raw(),b.raw(),prec);
  return r;
}

struct Slant {
  Ball m, constant;
  std::vector<Ball> u;
  int remaining=2048;

  Slant(const Data& x,double xi,double omega,double nu) : m(1+Ball::binary(nu)) {
    const Ball w=Ball::binary(omega), base=Ball::binary(nu)*w*w;
    for (double v:x) if (v!=xi) {
      const Ball d=Ball::binary(v)-Ball::binary(xi);
      u.push_back(d/sqrt(base+d*d));
    }
    Ball a,b;
    arb_gamma(a.raw(),((m+1)/2).raw(),prec);
    arb_gamma(b.raw(),(m/2).raw(),prec);
    constant=a/(b*sqrt(pi()));
  }
  Ball pdf(const Ball& t) const {
    return constant*exp(-(m+1)*log1p(t*t)/2);
  }
  Ball cdf(const Ball& t) const {
    if (arb_is_zero(t.raw())) return Ball(1)/2;
    if (!(t>0 || t<0)) return error(1);
    const Ball v=t*t, a=m/2, b=Ball(1)/2;
    Ball tail;
    if (v>1) arb_hypgeom_beta_lower(tail.raw(),a.raw(),b.raw(),(1/(1+v)).raw(),1,prec);
    else {
      arb_hypgeom_beta_lower(tail.raw(),b.raw(),a.raw(),(v/(1+v)).raw(),1,prec);
      tail=1-tail;
    }
    return t<0 ? tail/2 : 1-tail/2;
  }
  bool tail(const Ball& a) const {
    for (const auto& v:u) {
      const Ball t=a*abs(v);
      if (!(t>1 && 4*u.size()*t*pdf(t)<m)) return false;
    }
    return true;
  }
  // This slab never straddles zero. Its density extrema occur at the ends.
  bool cover(const Ball& l,const Ball& r,int depth=0) {
    if (--remaining<0 || depth>24) return false;
    Ball score,deriv;
    for (const auto& v:u) {
      const Ball a=l*v, b=r*v, t=hull(a,b);
      const Ball f=hull(pdf(a),pdf(b)), F=hull(cdf(a),cdf(b));
      if (!(F>0)) {score=error(1); deriv=error(1); break;}
      const Ball R=f/F;
      score+=v*R;
      deriv-=v*v*R*((m+1)*t/(1+t*t)+R);
    }
    if (score>0 || score<0 || deriv<0) return true;
    const Ball h=(l+r)/2;
    return cover(l,h,depth+1) && cover(h,r,depth+1);
  }
  Ball score(const Ball& a) const {
    Ball z;
    for (const auto& v:u) z+=v*pdf(a*v)/cdf(a*v);
    return z;
  }
  std::optional<double> solve() {
    Ball a=1;
    if (!cover(-1,0) || !cover(0,1)) return {};
    for (int j=0;!tail(a);++j) {
      if (j>=64 || !cover(a,2*a) || !cover(-2*a,-a)) return {};
      a*=2;
    }
    Ball l=-a,r=a;
    for (int j=0;j<prec-8;++j) {
      const Ball mid=(l+r)/2, s=score(mid);
      if (s>0) l=mid;
      else if (s<0) r=mid;
      else if (arb_is_zero(s.raw())) return rounded(mid);
      else return {};
      if (j>=52 && j%4==0)
        if (auto out=rounded(hull(l,r))) return out;
    }
    return {};
  }
};
} // namespace detail

inline Result<1> alpha(const Data& x,double xi,double omega,double nu) {
  if (!detail::valid(x,xi,nu) || !(omega>0 && std::isfinite(omega)))
    return {Status::Invalid};
  const auto [l,r]=std::minmax_element(x.begin(),x.end());
  if (*l==xi && *r==xi) return {Status::Multiple}; // whole real line
  if (*l>=xi || *r<=xi) return {Status::Unattained};
  if (x.size()>128) return {Status::Unresolved};
  if (detail::paired(x,xi)) return {Status::Certified,std::array<double,1>{0.}};
  if (x.size()>32 || nu>128) return {Status::Unresolved};
  for (int bits:{160,384}) {
    balls::Precision guard(bits);
    detail::Slant problem(x,xi,omega,nu);
    if (auto a=problem.solve()) return {Status::Certified,std::array<double,1>{*a}};
  }
  return {Status::Unresolved};
}

inline Result<1> symmetric_scale(const Data& x,double xi,double nu) {
  if (!detail::valid(x,xi,nu)) return {Status::Invalid};
  return student_scale({x.data(),x.size()},xi,nu);
}

// Joint fit with xi,nu held. Public order (omega,alpha).
inline Result<2> paired_joint(const Data& x,double xi,double nu) {
  if (!detail::valid(x,xi,nu)) return {Status::Invalid};
  if (x.size()>128 || !detail::paired(x,xi)) return {Status::Unresolved};
  const auto s=symmetric_scale(x,xi,nu);
  if (!s.coefficients) return {s.status};
  return {Status::Certified,std::array<double,2>{s.coefficients->front(),0.},s.in_domain};
}
} // namespace certified64::st
