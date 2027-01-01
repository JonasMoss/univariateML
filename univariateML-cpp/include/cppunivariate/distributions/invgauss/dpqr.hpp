// Inverse Gaussian distribution (actuar R-level: mean + shape;
// dispersion = 1/shape).
//
//   f(x)   = (shape/(2*pi*x^3))^(1/2) * exp(-shape*(x-mean)^2 / (2*x*mean^2))
//
// Log densities, normal Mills-ratio tails, and Newton inversion of the smaller
// log tail, with bisection on log q outside the natural range.
// r matches actuar's rinvgauss: one rnorm + one runif call per sample.

#pragma once

#include "../../core/libm.hpp"
#include "../../special/constants.hpp"
#include "../../special/special.hpp"
#include "../../special/normal_mills.hpp"
#include <algorithm>
#include <cmath>

namespace cppunivariate {
namespace distributions {

using cppunivariate::special::kNaN;
using cppunivariate::special::kNegInf;

namespace detail {
constexpr double kInvGaussYphiLarge = 5e5;
} // namespace detail

inline double dinvgauss(double x, double mean, double shape, bool log) {
  if (!(mean>0 && shape>0 && std::isfinite(mean) && std::isfinite(shape)) || std::isnan(x)) return special::kNaN;
  if (x<=0 || x==special::kPosInf) return log ? special::kNegInf : 0.0;
  const double lr=0.5*(std::log(shape)-std::log(x));
  const double z=x==mean ? 0.0 : std::copysign(libm::exp(std::log(std::abs(x-mean))-std::log(mean)+lr),x-mean);
  const double ld=0.5*std::log(shape)-0.91893853320467274178-1.5*std::log(x)-(0.5*z)*z;
  return log ? ld : libm::exp(ld);
}

namespace detail {
// One tail as phi(a)*mass, with a=(q/mean-1)*root and root=sqrt(shape/q).
// Dividing mass by root gives that tail over q*f(q).
struct InvGaussTail { double a,mass,root; bool valid; };
inline InvGaussTail invgauss_tail(double q,double mean,double shape,bool lower) {
  const double root=std::sqrt(shape/q),offset=(q-mean)/mean,a=offset*root;
  if (!std::isnormal(shape/q) || !std::isfinite(offset) || !(std::abs(a)<1e150) || !(root<1e150) ||
      !(a>-1 || lower) || (a==0 && q!=mean))
    return {special::kNaN,special::kNaN,special::kNaN,false};
  const double b=(q/mean+1)*root;
  const double mass=lower ? special::normal_mills(-a)+special::normal_mills(b)
                          : special::normal_mills_difference(a,2*root);
  return {a,mass,root,mass>0 && std::isfinite(mass)};
}
inline double invgauss_log(const InvGaussTail &t) {
  return (std::log(t.mass)-0.91893853320467274178)-(0.5*t.a)*t.a;
}
// The same tail on its natural scale, or zero where a factor is not normal.
inline double invgauss_natural(const InvGaussTail &t) {
  const double square=t.a*t.a,low=libm::fma(t.a,t.a,-square),e=libm::exp(-0.5*square);
  const double value=0.39894228040143267794*t.mass*libm::fma(e,-0.5*low,e);
  return std::isnormal(e) && std::isnormal(value) ? value : 0;
}
} // namespace detail

inline double pinvgauss(double q, double mean, double shape, bool lower_tail,
                        bool log_p) {
  if (!(mean>0 && shape>0 && std::isfinite(mean) && std::isfinite(shape)) || std::isnan(q)) return special::kNaN;
  if (q<=0) return special::tail_probability(special::tails_from_log(special::kNegInf,true),lower_tail,log_p);
  if (q==special::kPosInf) return special::tail_probability(special::tails_from_log(special::kNegInf,false),lower_tail,log_p);
  // Below the mean the lower tail may still pass 1/2; then use the upper one.
  for (const bool lower:{true,false}) {
    const auto t=detail::invgauss_tail(q,mean,shape,lower);
    if (!t.valid) break;
    const double lt=detail::invgauss_log(t);
    if (lower && !(t.a<0 && lt<=-0.6931471805599453)) continue;
    const double small=detail::invgauss_natural(t);
    if (small>0)
      return special::small_tail_probability(small,lower,lower_tail,log_p);
    return special::tail_probability(special::tails_from_log(lt,lower),lower_tail,log_p);
  }
  const double lr=0.5*(std::log(shape)-std::log(q)), root=libm::exp(lr);
  const double a=q==mean ? 0.0 : std::copysign(libm::exp(std::log(std::abs(q-mean))-std::log(mean)+lr),q-mean);
  const double b=libm::exp(special::log_sum_exp(std::log(q),std::log(mean))-std::log(mean)+lr);
  const double lphi=-(0.5*a)*a-0.91893853320467274178;
  const double lp=special::log_sum_exp(special::normal_log_upper(-a),lphi+special::normal_log_mills(b));
  if (lp < -0.6931471805599453)
    return special::tail_probability(special::tails_from_log(lp,true),lower_tail,log_p);
  double difference;
  if (lr+std::log(2.0) < -14.0+std::log1p(std::abs(a))) {
    // Midpoint derivative of M; the relative correction is O((b-a)^2).
    difference=std::log(2.0)+lr+special::normal_log_mills_slope(a+root);
  } else {
    difference=special::log_diff_exp(special::normal_log_mills(a),special::normal_log_mills(b));
  }
  const double lq=lphi+difference;
  return special::tail_probability(special::tails_from_log(lq,false),lower_tail,log_p);
}

inline double qinvgauss(double p, double mean, double shape, bool lower_tail,
                        bool log_p) {
  if (!(mean>0 && shape>0 && std::isfinite(mean) && std::isfinite(shape))) return special::kNaN;
  const auto t=special::quantile_log_tails(p,lower_tail,log_p);
  if (!t.valid) return special::kNaN;
  if (t.lower==special::kNegInf) return 0.0;
  if (t.upper==special::kNegInf) return special::kPosInf;
  const bool left=t.lower<t.upper;
  const double target=left?t.lower:t.upper;
  const double small=special::smaller_probability(p,left,lower_tail,log_p);
  // log X has a log-concave density, so both log tails are concave in log q
  // and Newton approaches monotonically after at most one step. Start at
  // a=-z or a=z, below the bound q<=2*shape/(pi*Q^2) from mean=infinity.
  const double z=std::sqrt(-2*target), c=z*std::sqrt(mean)/std::sqrt(shape);
  const double half=(c+std::hypot(c,2.0))/2;
  double q=left?mean/half/half:mean*half*half;
  if (!left) q=std::min(q,0.63661977236758134308*shape*libm::exp(-2*target));
  for (int k=0;k<100;++k) {
    const auto v=detail::invgauss_tail(q,mean,shape,left);
    if (!v.valid) break;
    const double natural=detail::invgauss_natural(v);
    const double error=natural>0 && std::isnormal(small) ? special::log_positive_ratio(natural,small)
                                                       : detail::invgauss_log(v)-target;
    const double step=error*(left?-1:1)*v.mass/v.root;
    const double next=libm::fma(q,std::expm1(step),q);
    if (!std::isnormal(next)) break;
    // The slopes of both log tails change by at most a factor exp(|step|)
    // times (1+a*b), which leaves the last displacement negligible.
    if (step*step*(1+std::abs(v.a)*(std::abs(v.a)+2*v.root))<1e-17) return next;
    q=next;
  }
  // Extreme scales leave the natural range: bisect on log q instead.
  double lo=-746.0, hi=710.0;
  for (int k=0;k<160;++k) {
    const double mid=lo+(hi-lo)/2;
    if (mid==lo || mid==hi) break;
    const double v=pinvgauss(libm::exp(mid),mean,shape,left,true);
    if (left ? v<target : v>target) lo=mid; else hi=mid;
  }
  return libm::exp(lo+(hi-lo)/2);
}

template <typename Rng>
inline double rinvgauss(Rng &rng, double mean, double shape) {
  // Bit-for-bit port of actuar's rinvgauss: phi = 1/shape (dispersion form).
  const double phi = 1.0 / shape;
  const double z = rng.rnorm();
  const double yphi = z * z * phi * mean;
  double x;
  if (yphi > detail::kInvGaussYphiLarge) {
    x = 1.0 / yphi;
  } else {
    x = 1.0 + yphi / 2.0 * (1.0 - std::sqrt(1.0 + 4.0 / yphi));
  }
  const double u = rng.runif(0.0, 1.0);
  return mean * ((u <= 1.0 / (1.0 + x)) ? x : 1.0 / x);
}

} // namespace distributions
} // namespace cppunivariate
