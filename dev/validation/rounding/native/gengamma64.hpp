// Fixed Prentice shape. See gengamma64.md for global arguments and budgets.
#pragma once
#include "arb64.hpp"
#include <algorithm>
#include <vector>

namespace certified64::gengamma {
using Data = std::vector<double>;
struct Fit {
  Status status;
  std::optional<double> mu{}, sigma{};
  bool in_domain = false;
};

namespace detail {
using namespace balls;
inline Ball hull(const Ball& a, const Ball& b) {
  Ball h;
  arb_union(h.raw(),a.raw(),b.raw(),prec);
  return h;
}

struct Profile {
  std::vector<Ball> y;
  Ball q, pivot, mean;
  std::optional<double> mu;
  std::size_t anchor;

  Profile(const Data& xs, double shape, std::optional<double> held)
    : q(Ball::binary(shape)), mu(held) {
    const auto [lo,hi]=std::minmax_element(xs.begin(),xs.end());
    anchor=(shape>0 ? hi : lo)-xs.begin();
    Ball product=1;
    for (double x:xs) {
      product*=Ball::binary(x);
      y.push_back(log(Ball::binary(x)));
    }
    pivot=y[anchor];
    mean=log(product)/xs.size();
  }

  // Log power mean. Center at the extremal log observation so the
  // exponent is nonpositive and one weight is exactly unity.
  Ball location(const Ball& s) const {
    const Ball t=q/s;
    Ball sum;
    for (std::size_t i=0;i<y.size();++i)
      if (i!=anchor) sum+=expm1(t*(y[i]-pivot));
    return pivot+log1p(sum/y.size())/t;
  }

  // Positive below the optimum, negative above. Only called for Q != 0.
  Ball score(const Ball& s) const {
    const Ball t=q/s;
    if (mu) {
      Ball sum;
      for (const Ball& v:y) {
        const Ball z=t*(v-Ball::binary(*mu));
        if (z>1500) return 1; // this summand alone exceeds n Q^2
        sum+=z*expm1(z);
      }
      return sum-y.size()*q*q;
    }
    Ball total=y.size(), num;
    for (std::size_t i=0;i<y.size();++i) if (i!=anchor) {
      const Ball h=expm1(t*(y[i]-pivot));
      total+=h;
      num+=h*(y[i]-mean);
    }
    return t*num-q*q*total;
  }

  Fit pack(const Ball& m, const Ball& s, bool fixed_scale) const {
    Fit out{Status::Certified};
    if (!fixed_scale) {
      if (arb_ge(s.raw(),(pow2(1024)-pow2(970)).raw())) return {Status::OutOfRange};
      out.sigma=rounded(s);
      if (!out.sigma) return {Status::Unresolved};
    }
    if (!mu) {
      out.mu=rounded(m);
      if (!out.mu) return {Status::Unresolved};
    }
    out.in_domain=!out.sigma || *out.sigma>0;
    return out;
  }

  Fit solve() const {
    // Find a power-of-two bracket before ordinary bisection. A missed
    // bracket is never taken as evidence for a boundary or an escape.
    int l=-1200, r=2200;
    if (!(score(pow2(l))>0 && score(pow2(r))<0)) return {Status::Unresolved};
    while (r-l>1) {
      const int j=l+(r-l)/2;
      const Ball f=score(pow2(j));
      if (f>0) l=j;
      else if (f<0) r=j;
      else break;
    }
    Ball a=pow2(l), b=pow2(r);
    for (int i=0;i<prec-8;++i) {
      if (i>=53 && (i%8==0 || i==prec-9)) {
        const auto fit=pack(mu ? Ball() : hull(location(a),location(b)),hull(a,b),false);
        if (fit.status!=Status::Unresolved) return fit;
      }
      const Ball m=((a+b)/2).mid(), f=score(m);
      if (f>0) a=m;
      else if (f<0) b=m;
      else if (arb_is_zero(f.raw())) return pack(mu ? Ball() : location(m),m,false);
      else break;
    }
    return {Status::Unresolved};
  }
};
} // namespace detail

inline Fit fit(const Data& xs, double shape, std::optional<double> mu={},
               std::optional<double> sigma={}) {
  using namespace detail;
  if (xs.empty() || !std::isfinite(shape) || (mu && sigma) ||
      (mu && !std::isfinite(*mu)) || (sigma && (!std::isfinite(*sigma) || *sigma<=0)))
    return {Status::Invalid};
  for (double x:xs) if (!(x>0 && std::isfinite(x))) return {Status::Invalid};
  const bool constant=std::all_of(xs.begin(),xs.end(),[&](double x){return x==xs[0];});
  if (!sigma && constant && (!mu || (*mu==0 && xs.front()==1))) return {Status::Unbounded};
  if (xs.size()>128) return {Status::Unresolved};
  for (int bits:{160,384,1280,2560,4608}) {
    Precision guard(bits);
    Profile p(xs,shape,mu);
    Fit result{Status::Unresolved};
    if (sigma) {
      Ball m;
      if (constant || shape==0) m=p.mean;
      else if (shape==*sigma) {
        Ball sum;
        for (double x:xs) sum+=Ball::binary(x);
        m=log(sum/xs.size());
      } else m=p.location(Ball::binary(*sigma));
      result=p.pack(m,0,true);
    } else if (shape==0) {
      const Ball m=mu ? Ball::binary(*mu) : p.mean;
      Ball sum;
      for (const Ball& v:p.y) sum+=(v-m)*(v-m);
      result=p.pack(m,sqrt(sum/xs.size()),false);
    } else result=p.solve();
    if (result.status!=Status::Unresolved) return result;
  }
  return {Status::Unresolved};
}
} // namespace certified64::gengamma
