// Exact Tukey lambda subproblems. See tlambda64.md.
#pragma once
#include "result64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <vector>

namespace certified64::tlambda {
using Data=std::vector<double>;
struct Fit {
  Status status;
  // Free coordinates in public order. A location interval uses both ends.
  Data words{};
  bool in_domain=false;
};

namespace detail {
using Int=boost::multiprecision::cpp_int;
using Word=std::uint64_t;
constexpr Word inf=Word(0x7ff)<<52;
constexpr Word minus=Word(1)<<63;

// Units of 2^-1075 include all finite words and their rounding cuts.
inline Int units(Word w,bool midpoint=false) {
  const unsigned e=(w>>52)&2047;
  Word m=w&((Word(1)<<52)-1);
  if (e) m+=Word(1)<<52;
  Int z=0;
  bit_set(z,e ? e-1 : 0);
  z*=2*m+midpoint;
  return w&minus ? -z : z;
}
inline Int grid(double x) {
  Word w;
  std::memcpy(&w,&x,sizeof w);
  return units(w);
}
template<class Compare>
std::optional<double> search(Compare compare) {
  const bool neg=compare(Int(0))<0;
  Word lo=0,hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Int cut=units(w,true);
    const int side=neg ? -compare(-cut) : compare(cut);
    if (side>0 || (!side && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {};
  if (neg) lo|=minus;
  double x;
  std::memcpy(&x,&lo,sizeof x);
  return x;
}
inline std::optional<double> exact(const Int& x) {
  return search([&](const Int& cut){return x.compare(cut);});
}

// Shape 1/2, where the log derivative in t=(x-mu)/(2 sigma)
// is -t(3-t^2)/((1-t^2)(2-t^2)).
inline std::optional<double> half(const Data& xs,const Int& held,bool location) {
  return search([&](const Int& cut) {
    if (!location && cut<=0) return 1;
    const Int& m=location ? cut : held;
    const Int width=2*(location ? held : cut);
    const Int a=width*width;
    Int p=0,q=1;
    for (double x:xs) {
      const Int d=grid(x)-m;
      if (d>=width) return 1;
      if (d<=-width) return location ? -1 : 1;
      const Int y=d*d;
      const Int den=(a-y)*(2*a-y);
      p=p*den+q*(location ? d : y)*(3*a-y);
      q*=den;
    }
    if (!location) p-=xs.size()*q;
    return (p>0)-(p<0);
  });
}
} // namespace detail

inline Fit fit(Data xs,std::optional<double> mu={},std::optional<double> sigma={},
               std::optional<double> lambda={}) {
  using namespace detail;
  if (xs.empty() || (mu && sigma && lambda) || (mu && !std::isfinite(*mu)) ||
      (sigma && (!std::isfinite(*sigma) || *sigma<=0)) ||
      (lambda && !std::isfinite(*lambda))) return {Status::Invalid};
  for (double x:xs) if (!std::isfinite(x)) return {Status::Invalid};
  const auto [l,h]=std::minmax_element(xs.begin(),xs.end());
  const Int L=grid(*l),H=grid(*h),M=mu ? grid(*mu) : (L+H)/2;
  const Int R=std::max(Int(M-L),Int(H-M));
  if (!sigma && !R) return {Status::Unbounded};
  if (!lambda && !sigma) {
    if (mu) {
      // Holding location removes the lower shape bound.
      if (std::find(xs.begin(),xs.end(),*mu)!=xs.end()) return {Status::Unbounded};
      for (double x:xs) if (abs(grid(x)-M)!=R) return {Status::Unresolved};
    } else {
      const std::size_t n=xs.size();
      std::size_t count=0;
      for (double x:xs) {
        if (x!=*l && x!=*h) return {Status::Unresolved};
        count+=x==*l;
      }
      if (count!=n-count) return {Status::Unbounded};
    }
  }
  const double k=lambda.value_or(1.);
  std::optional<double> left=mu,right,s=sigma;
  if (k==1 || k==2) {
    const int mult=k==1 ? 1 : 2;
    if (sigma) {
      const Int w=grid(*sigma)/mult;
      if (w<R) return {lambda ? Status::Invalid : Status::Unresolved};
      if (!mu) {
        left=exact(H-w);
        if (H-w<L+w) {
          right=exact(L+w);
          if (!right) return {Status::OutOfRange};
        }
      }
    } else {
      if (!mu) left=exact(M);
      s=exact(mult*R);
    }
  } else if (k==.5) {
    if (xs.size()>32) return {Status::Unresolved};
    if (sigma) {
      if (2*grid(*sigma)<=R) return {Status::Invalid};
      left=half(xs,grid(*sigma),true);
    } else {
      if (!mu) {
        std::sort(xs.begin(),xs.end());
        for (std::size_t i=0;i<xs.size();++i)
          if (grid(xs[i])+grid(xs[xs.size()-1-i])!=2*M) return {Status::Unresolved};
        left=exact(M);
      }
      s=half(xs,M,false);
    }
  } else return {Status::Unresolved};
  if (!left || !s) return {Status::OutOfRange};
  Fit out{right ? Status::Multiple : Status::Certified};
  if (!mu) out.words.push_back(*left);
  if (right) out.words.push_back(*right);
  if (!sigma) out.words.push_back(*s);
  if (!lambda) out.words.push_back(1.);
  auto supported=[&](double center) {
    const Int v=grid(center),d=std::max(Int(v-L),Int(H-v));
    if (k==.5) return 2*grid(*s)>d;
    return grid(*s)>0 && grid(*s)>=(k==1 ? d : 2*d);
  };
  out.in_domain=supported(*left) && (!right || supported(*right));
  return out;
}
} // namespace certified64::tlambda
