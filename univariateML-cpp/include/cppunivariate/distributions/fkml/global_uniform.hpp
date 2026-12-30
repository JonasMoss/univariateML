#pragma once
#include "holds.hpp"

// Sufficient tests over the entire fitted square. See dev/research/fkml/global_uniform.md.
namespace cppunivariate::fkml::global_uniform {

typedef holds_detail::UInt UInt;

inline void accumulate(UInt& total, const UInt& value) {
  for (std::size_t i=0;i<value.word.size();++i) total.add(i,value.word[i]);
}

// Unscaled count, unlike holds_detail::count.
inline UInt times(const UInt& value, std::size_t n) {
  UInt factor;
  factor.word[0]=n;
  return fixed_uint::multiply(value,factor);
}

// Precondition: finite lo <= hi. Units are 2^-1074.
inline UInt distance(double lo, double hi) {
  if (lo>=0) return fixed_uint::difference(holds_detail::magnitude(hi),holds_detail::magnitude(lo));
  if (hi<=0) return fixed_uint::difference(holds_detail::magnitude(lo),holds_detail::magnitude(hi));
  auto result=holds_detail::magnitude(lo);
  accumulate(result,holds_detail::magnitude(hi));
  return result;
}

// Sorted, nonconstant sample. Test uniform <=cx empirical by the put
// transform at every knot, including equality at the right endpoint.
inline bool spreads(const std::vector<double>& y, const UInt& width) {
  UInt put;
  const auto twice=times(width,2);
  for (std::size_t i=1;i<y.size();++i) {
    if (y[i]==y[i-1]) continue;
    accumulate(put,times(distance(y[i-1],y[i]),i));
    const auto t=distance(y.front(),y[i]);
    const int sign=fixed_uint::compare(fixed_uint::multiply(twice,put),times(fixed_uint::multiply(t,t),y.size()));
    if (sign<0) return false;
    if (y[i]==y.back()) return sign==0;
  }
  return false;
}

inline bool clusters(const std::vector<double>& y, const UInt& width) {
  if (y.size()%2) return false;
  UInt loss;
  for (std::size_t i=0;i<y.size()/2;++i) {
    accumulate(loss,distance(y.front(),y[i]));
    accumulate(loss,distance(y[y.size()-1-i],y.back()));
    if (fixed_uint::compare(times(loss,64),width)>0) return false;
  }
  return true;
}

inline bool wins(span x) {
  if (x.size()<2 || !std::all_of(x.begin(),x.end(),[](double t){return std::isfinite(t);}))
    return false;
  std::vector<double> y(x.begin(),x.end());
  std::sort(y.begin(),y.end());
  if (y.front()==y.back()) return false;
  const auto width=distance(y.front(),y.back());
  return clusters(y,width) || spreads(y,width);
}
}  // namespace cppunivariate::fkml::global_uniform
