// Jones and Pewsey's sinh-arcsinh normal. Work with the argument
// of sinh so both log tails survive far beyond probability underflow.
#pragma once
#include "../norm/dpqr.hpp"
#include "../../core/precision.hpp"
#include "../../special/compensated_log.hpp"

namespace cppunivariate { namespace sas_detail {

typedef ExtendedReal Real;
namespace tw=special::two_word;
constexpr Real half_log_tau=CPPUNIV_EXTENDED_LITERAL(.91893853320467274,.918938533204672741780329736L);

inline bool valid(double mu,double sigma,double epsilon,double delta) {
  return std::isfinite(mu) && std::isfinite(epsilon) &&
      sigma>0 && std::isfinite(sigma) && delta>0 && std::isfinite(delta);
}

// When two large shape terms cancel, the low word of the reduced
// logarithm is magnified by delta. Sum the entire series in two words.
inline tw::Number logarithm(tw::Number x,bool precise) {
  if (!precise) return tw::log(x);
  const auto a=special::compensated_log::logarithm({x.high,x.low});
  return {a.high,a.low};
}

// Carry the low word through subtraction of the shape offset. For
// small ratios use asinh(x) = 2 atanh(x/(1+hypot(1,x))).
inline tw::Number inverse_sinh(tw::Number x,bool precise=false) {
  if (x.high<0) return tw::negative(inverse_sinh(tw::negative(x),precise));
  if (x.high>1e14) return tw::add(logarithm(x,precise),tw::log_two());
  if (x.high<1e-14) return x;
  const auto h=tw::root(tw::add({1,0},tw::multiply(x,x)));
  if (x.high<.3 && !precise) return tw::twice_atanh(tw::divide(x,tw::add({1,0},h)));
  return logarithm(tw::add(x,h),precise);
}

struct Transform {
  double u,log_radius;
  Transform(double x,double mu,double sigma,double epsilon,double delta) {
    auto y=tw::sum(x,-mu);
    const bool large=!std::isfinite(y.high);
    if (large) y=tw::sum(x/2,-mu/2);
    const bool tiny=std::max(std::abs(y.high),sigma)<std::numeric_limits<double>::min();
    const double h=tiny ? std::hypot(std::ldexp(y.high,54),std::ldexp(sigma,54)) :
                          std::hypot(y.high,large ? sigma/2 : sigma);
    log_radius=std::isfinite(h) ? std::log(h)+(large ? 1 : tiny ? -54 : 0)*tw::log_two().high
                               : std::log(std::hypot(y.high/2,sigma/2))+tw::log_two().high;
    if (y.high==0) {u=-epsilon; return;}
    int ey,es;
    std::frexp(y.high,&ey);
    const double s=std::frexp(sigma,&es);
    const auto ratio=tw::divide(tw::scaled(y,-ey),{s,0});
    const int power=ey-es+int(large);
    const bool precise=delta>32 && std::abs(epsilon)>32;
    tw::Number t;
    if (power>50) {
      const auto a=y.high<0 ? tw::negative(ratio) : ratio;
      t=tw::add(logarithm(a,precise),tw::multiply(tw::log_two(),{double(power+1),0}));
      if (y.high<0) t=tw::negative(t);
    } else if (power < -50) {
      int ed;
      const double d=std::frexp(delta,&ed);
      const auto v=tw::scaled(tw::multiply(ratio,{d,0}),power+ed);
      u=tw::add(v,{-epsilon,0}).high;
      return;
    } else t=inverse_sinh(tw::scaled(ratio,power),precise);
    u=tw::add(tw::multiply(t,{delta,0}),{-epsilon,0}).high;
  }
};

// Combine the exponential and scale in binary exponents. In particular,
// sinh(v) can overflow even when sigma*sinh(v) is an ordinary number.
inline double from_normal(tw::Number z,double mu,double sigma,double epsilon,double delta) {
  const auto a=tw::add(inverse_sinh(z),{epsilon,0});
  const auto v=tw::divide(a,{delta,0});
  const double h=std::abs(v.high);
  if (h>1500) return std::copysign(special::kPosInf,v.high);
  if (h<1e-15 && a.high!=0) {
    int ea,ed;
    std::frexp(a.high,&ea);
    const double d=std::frexp(delta,&ed);
    return tw::affine(mu,sigma,tw::divide(tw::scaled(a,-ea),{d,0}),ea-ed);
  }
  if (h<.5) {
    const auto s=tw::add(tw::expm1(v),tw::negative(tw::expm1(tw::negative(v))));
    return tw::affine(mu,sigma,s,-1);
  }
  const auto w=v.high<0 ? tw::negative(v) : v;
  const auto exp=tw::exponential(w);
  auto s=tw::add({1,0},exp.fraction);
  if (h<40) s=tw::multiply(s,tw::negative(tw::expm1(tw::scaled(tw::negative(w),1))));
  return tw::affine(mu,sigma,v.high<0 ? tw::negative(s) : s,exp.exponent-1);
}

inline Real log_kernel(Real z) {
  // log cosh(u) - sinh(u)^2/2, z = sinh(u).
  if (!std::isfinite(z)) return -INFINITY;
  if (std::abs(z)>1e8) return -(z/2)*z;
  return (std::log1p(z*z)-z*z)/2;
}

} // namespace sas_detail
namespace distributions {

inline double dsas(double x,double mu,double sigma,double epsilon,double delta,bool log) {
  if (!sas_detail::valid(mu,sigma,epsilon,delta) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  if (epsilon==0 && delta==1) return dnorm(x,mu,sigma,log);
  const sas_detail::Transform t(x,mu,sigma,epsilon,delta);
  const auto ld=std::log(delta)-t.log_radius-sas_detail::half_log_tau+
                sas_detail::log_kernel(std::sinh(t.u));
  return log ? ld : std::exp(ld);
}

inline double psas(double q,double mu,double sigma,double epsilon,double delta,
                   bool lower_tail,bool log_p) {
  if (!sas_detail::valid(mu,sigma,epsilon,delta) || std::isnan(q)) return special::kNaN;
  if (!std::isfinite(q) || (epsilon==0 && delta==1)) return pnorm(q,mu,sigma,lower_tail,log_p);
  const sas_detail::Transform t(q,mu,sigma,epsilon,delta);
  return pnorm(std::sinh(t.u),0,1,lower_tail,log_p);
}

inline double qsas(double p,double mu,double sigma,double epsilon,double delta,
                   bool lower_tail,bool log_p) {
  if (!sas_detail::valid(mu,sigma,epsilon,delta)) return special::kNaN;
  if (epsilon==0 && delta==1) return qnorm(p,mu,sigma,lower_tail,log_p);
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  if (std::isinf(tails.lower)) return special::kNegInf;
  if (std::isinf(tails.upper)) return special::kPosInf;
  const auto z=special::two_word::normal_quantile(p,lower_tail,log_p);
  return sas_detail::from_normal(z,mu,sigma,epsilon,delta);
}

template<typename Rng>
inline double rsas(Rng& rng,double mu,double sigma,double epsilon,double delta) {
  if (!sas_detail::valid(mu,sigma,epsilon,delta)) return special::kNaN;
  if (epsilon==0 && delta==1) return rnorm(rng,mu,sigma);
  return sas_detail::from_normal({rng.rnorm(),0},mu,sigma,epsilon,delta);
}

} } // namespace cppunivariate::distributions
