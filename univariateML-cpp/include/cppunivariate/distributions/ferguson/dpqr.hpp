// Ferguson's fixed fourth-power example. The triangular part has mass
// 1-theta, half-width (1-theta) exp(-b) and peak exp(b).
#pragma once
#include "../../core/libm.hpp"
#include "../../special/compensated_log.hpp"
#include "../../core/precision.hpp"

namespace cppunivariate { namespace ferguson_detail {
constexpr double log2=.69314718055994530942;
inline bool valid(double theta) {return theta>=0 && theta<=1;}
inline double height_log(double theta) {
  if (theta<.1) return std::expm1(-4*std::log1p(-theta));
  const double r=1/(1-theta);
  return (r*r)*(r*r)-1;
}

struct Law {
  double t,k,b,width;
  explicit Law(double theta):t(theta),k(1-t),b(t==1 ? 0 : height_log(t)),width(k*std::exp(-b)) {}
  // Linear tent ordinate. Equality must precede the width test. When
  // width underflows only the centre is inside on the binary64 grid.
  double tent(double x) const {
    if (x==t) return 1;
    const double distance=std::abs(x-t);
    if (width==0 || distance>1.01*width) return 0;
    if (distance<.99*width) return 1-distance/width;
    if (t==0) return 1-distance;
    namespace c=special::compensated_log;
    const auto a=c::sum(1,-t);
    const auto a2=c::multiply(a,a);
    const auto exponent=c::add({1,0},c::negative(c::divide({1,0},c::multiply(a2,a2))));
    const auto w=c::multiply(a,c::exponential_negative(exponent));
    const auto gap=c::add(w,x<t ? c::sum(x,-t) : c::sum(t,-x));
    return std::max(0.,c::divide(gap,w).high);
  }
  double log_density(double x) const {
    const double base=std::log(t)-log2;
    if (t==1) return base;
    const double z=tent(x);
    return z==0 ? base : special::log_sum_exp(base,b+std::log(z));
  }
};
} // namespace ferguson_detail
namespace distributions {
inline double dferguson(double x,double theta,bool log) {
  if (!ferguson_detail::valid(theta) || std::isnan(x)) return special::kNaN;
  if (std::abs(x)>1) return log ? special::kNegInf : 0;
  const double ld=ferguson_detail::Law(theta).log_density(x);
  return log ? ld : std::exp(ld);
}

inline double pferguson(double q,double theta,bool lower_tail,bool log_p) {
  if (!ferguson_detail::valid(theta) || std::isnan(q)) return special::kNaN;
  if (std::abs(q)>=1)
    return special::tail_probability(special::tails_from_log(special::kNegInf,q<0),lower_tail,log_p);
  const ferguson_detail::Law law(theta);
  const bool left=q<=theta;
  const double z=law.tent(q);
  // On the far side of the uniform median form the smaller tail
  // directly too. In particular S(theta)=(1-theta^2)/2.
  const double fraction=left==lower_tail ? z*z*.5 : 1-z*z*.5;
  const double p=theta*((lower_tail ? 1+q : 1-q)*.5)+law.k*fraction;
  if (!log_p && p>=std::numeric_limits<double>::min()) return p;
  if (p>.5) return std::log1p(-pferguson(q,theta,!lower_tail,false));
  const double lp=special::log_sum_exp(std::log(theta)+std::log1p(lower_tail ? q : -q)-ferguson_detail::log2,
      std::log(law.k)+(left==lower_tail ? 2*std::log(z)-ferguson_detail::log2 : std::log(fraction)));
  return log_p ? lp : std::exp(lp);
}

inline double qferguson(double p,double theta,bool lower_tail,bool log_p) {
  if (!ferguson_detail::valid(theta)) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  if (std::isinf(t.lower)) return -1;
  if (std::isinf(t.upper)) return 1;
  const ferguson_detail::Law law(theta);
  namespace tw=special::two_word;
  const auto mass=log_p ? tw::exp({p,0}) : tw::Number{p,0};
  const auto deviation=tw::add(mass,{-.5,0});
  const auto d=tw::add(lower_tail ? deviation : tw::negative(deviation),
                       tw::multiply({-.5*theta,0},{theta,0}));
  const bool left=d.high<=0;
  const double lp=left ? t.lower : t.upper;
  // Outside the tent invert the uniform part. The gap expression
  // remains accurate for a nearly full-width triangle.
  const double gap=(left ? 2*theta : 0)-law.k*std::expm1(-law.b);
  const double base=theta*.5*gap;
  // Compare mass to the centre, not to a rounded endpoint CDF.
  // When theta is just below one the latter can round to F(theta).
  const double c=theta*.5*law.width;
  const bool outside=theta>.5 ? std::abs(d.high)>=law.k*.5+c : lp<=std::log(base);
  if (theta==1 || (theta>0 && outside)) {
    if (theta==1) return (lower_tail ? 2 : -2)*deviation.high;
    const auto u=left==lower_tail ? mass : tw::add({1,0},tw::negative(mass));
    const double x=tw::divide(tw::add(u,{-.5*theta,0}),{.5*theta,0}).high;
    return left ? x : -x;
  }
  // Inside the tent solve the quadratic in distance from the mode.
  // Rationalize the subtractive root, including the flat endpoint.
  const double disc=c*c+2*law.k*std::max(0.,std::exp(lp)-base);
  return libm::fma(law.width,2*d.high/(law.k+c+std::sqrt(disc)),theta);
}

template<typename Rng>
inline double rferguson(Rng& rng,double theta) {
  if (!ferguson_detail::valid(theta)) return special::kNaN;
  return qferguson(rng.runif(0.,1.),theta,true,false);
}
} } // namespace cppunivariate::distributions
