#pragma once
#include "../../core/fixed_uint.hpp"
#include "../../core/span.hpp"
#include <algorithm>
#include <cmath>

namespace cppunivariate { namespace gh_detail {

// As delta=1/alpha goes to zero at a sample extreme, let the tilt
// approach the appropriate end at fixed distance from alpha. For
// negative index the m hits now compete with only one power of
// lambda per miss, versus two when the tail coefficients stay fixed.
inline bool endpoint_spike(span x,double lambda,double mu) {
  if (!(lambda<1)) return false;
  const auto bounds=std::minmax_element(x.begin(),x.end());
  const auto diverges=[&](double knot) {
    if (!std::isnan(mu) && mu!=knot) return false;
    const std::size_t hits=std::count(x.begin(),x.end(),knot);
    return std::fma(lambda,double(x.size()-hits),double(hits))>0;
  };
  return diverges(*bounds.first) || diverges(*bounds.second);
}

// Exact sign of 2(-lambda-1)|sum(x-mu)| - n alpha delta^2.
// Each binary64 factor is a multiple of 2^-1152 with integer part
// below 2^2176 in these units. Three factors, one 64-bit count and
// the extra bits for subtraction and doubling fit in 104 words.
inline int tilt_endpoint(span x,double lambda,double alpha,double delta,double mu) {
  if (!(lambda < -1)) return 0;
  namespace fu=fixed_uint;
  typedef fu::Magnitude<104> Integer;
  const auto add=[](Integer& target,double a) {
    if (a==0) return;
    int e;
    const auto m=std::uint64_t(std::ldexp(std::frexp(std::abs(a),&e),53));
    target.deposit(m,e-53+1152);
  };
  const auto magnitude=[&](double a) {
    Integer result;
    add(result,a);
    return result;
  };
  Integer pos,neg;
  for (double v:x) {
    add(v>0 ? pos : neg,v);
    add(mu<0 ? pos : neg,mu);
  }
  const int sign=fu::compare(pos,neg);
  if (!sign) return 0;
  const auto sum=sign>0 ? fu::difference(pos,neg) : fu::difference(neg,pos);
  const auto shape=fu::difference(magnitude(-lambda),magnitude(1));
  const auto left=fu::multiply(fu::multiply(shape,sum),magnitude(2));
  Integer n;
  n.word[0]=x.size();
  const auto d=magnitude(delta);
  const auto right=fu::multiply(fu::multiply(n,magnitude(alpha)),fu::multiply(d,d));
  return fu::compare(left,right)>=0 ? sign : 0;
}

} } // namespace cppunivariate::gh_detail
