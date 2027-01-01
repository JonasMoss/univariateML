#pragma once
#include "../../core/libm.hpp"
#include "../../core/fixed_uint.hpp"
#include "dpqr.hpp"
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
    return libm::fma(lambda,double(x.size()-hits),double(hits))>0;
  };
  return diverges(*bounds.first) || diverges(*bounds.second);
}

// Each binary64 factor is a multiple of 2^-1152 with integer part
// below 2^2176 in these units. Three factors, one 64-bit count and
// the extra bits for subtraction and doubling fit in 104 words.
struct TiltSample {
  using Integer=fixed_uint::Magnitude<104>;
  Integer sum;
  std::size_t count;
  int sign;

  static void add(Integer& target,double a) {
    if (a==0) return;
    int e;
    const auto m=std::uint64_t(std::ldexp(std::frexp(std::abs(a),&e),53));
    target.deposit(m,e-53+1152);
  }
  static Integer magnitude(double a) {
    Integer result;
    add(result,a);
    return result;
  }
  TiltSample(span x,double mu):count(x.size()) {
    Integer pos,neg;
    for (double v:x) {
      add(v>0 ? pos : neg,v);
      add(mu<0 ? pos : neg,mu);
    }
    sign=fixed_uint::compare(pos,neg);
    sum=sign>0 ? fixed_uint::difference(pos,neg) : fixed_uint::difference(neg,pos);
  }

  // Exact comparison of 2(-lambda-1)|sum(x-mu)| and n alpha delta^2.
  int endpoint(double lambda,double alpha,double delta) const {
    if (!(lambda < -1) || !sign) return 0;
    namespace fu=fixed_uint;
    const auto shape=fu::difference(magnitude(-lambda),magnitude(1));
    const auto left=fu::multiply(fu::multiply(shape,sum),magnitude(2));
    Integer n;
    n.word[0]=count;
    const auto d=magnitude(delta);
    const auto right=fu::multiply(fu::multiply(n,magnitude(alpha)),fu::multiply(d,d));
    return fu::compare(left,right)>=0 ? sign : 0;
  }

  // Convert only after cancellation. Even the absolute empirical
  // mean may lie outside the floating-point range.
  Real log_mean() const {
    for (int i=int(sum.word.size())-1;i>=0;--i) if (sum.word[i]) {
      Real head=sum.word[i];
      if (i) head+=std::ldexp(Real(sum.word[i-1]),-64);
      return std::log(head/count)+(64*i-1152)*gig_detail::log2_value;
    }
    return -INFINITY;
  }
};

} } // namespace cppunivariate::gh_detail
