// Nakagami(shape, scale): X^2 ~ Gamma(shape, scale/shape).
#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include "../../special/gamma_inverse.hpp"
#include <cmath>
namespace cppunivariate {
namespace distributions {
inline double naka_logtail(double x, double a, bool lower) {
  if (x == 0) return lower ? special::kNegInf : 0;
  if (std::isinf(x)) return lower ? 0 : special::kNegInf;
  const CPPUNIV_EXTENDED_REAL other=special::gamma_cdf_extended(x,a,!lower);
  if (other < CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)) return static_cast<double>(std::log1p(-other));
  const CPPUNIV_EXTENDED_REAL v=special::gamma_cdf_extended(x,a,lower);
  // A subnormal tail has lost its digits.
  if (v >= std::numeric_limits<CPPUNIV_EXTENDED_REAL>::min()) return static_cast<double>(std::log(v));
  // Underflowed upper tail: Lentz continued fraction for Gamma(a,x).
  if (!lower && x > a) {
    double b=x+1-a, c=1e300, h=1/b, dd=h;
    bool converged=false;
    for (int i=1;i<10000;++i) {
      const double an=-static_cast<double>(i)*(i-a);
      b+=2; dd=an*dd+b; if (std::abs(dd)<1e-300) dd=1e-300;
      c=b+an/c; if (std::abs(c)<1e-300) c=1e-300;
      dd=1/dd; const double delta=dd*c; h*=delta;
      if (std::abs(delta-1)<1e-15) { converged=true; break; }
    }
    if (!converged) return special::kNaN;
    return a*std::log(x)-x-special::lgamma(a)+std::log(h);
  }
  // Underflowed lower tail: convergent incomplete-gamma power series.
  double term=1, sum=1;
  for (int i=1;i<10000;++i) {
    term*=x/(a+i); sum+=term;
    if (term<sum*1e-16) return a*std::log(x)-x-special::lgamma(a+1)+std::log(sum);
  }
  return special::kNaN;
}


inline bool naka_valid(double shape,double scale) {
  return std::isfinite(shape) && std::isfinite(scale) && shape>0 && scale>0;
}
inline double dnaka(double x,double shape,double scale,bool log=false) {
  if (!naka_valid(shape,scale) || std::isnan(x)) return special::kNaN;
  if (x<0 || std::isinf(x)) return log ? special::kNegInf : 0;
  double v;
  if (x==0) v=shape<0.5 ? special::kPosInf : shape>0.5 ? special::kNegInf :
    std::log(2.0)+0.5*(std::log(shape)-std::log(scale))-special::lgamma(shape);
  else {
    const double lx=std::log(x), rate=std::log(shape)-std::log(scale);
    if (shape<16) v=std::log(2.0)+shape*rate-special::lgamma(shape)+(2*shape-1)*lx-std::exp(2*lx+rate);
    else {
      int exponent=0;
      const double mantissa=std::frexp(x,&exponent);
      const double squared=mantissa*mantissa;
      const double scaled_scale=std::scalbn(scale,-2*exponent);
      double penalty;
      if(scaled_scale>0 && squared>=scaled_scale*0.5 && squared<=scaled_scale*2) {
        const double u=libm::fma(mantissa,mantissa,-scaled_scale)/scaled_scale;
        penalty=special::scaled_positive_deviance(shape,u);
      } else {
        const double lr=scaled_scale>=std::numeric_limits<double>::min() && std::isfinite(scaled_scale)
            ? std::log(squared)-std::log(scaled_scale) : 2*lx-std::log(scale);
        penalty=shape*(std::expm1(lr)-lr);
      }
      v=std::log(2.0)+0.5*std::log(shape)-lx-0.91893853320467274178
          -special::density_stirling_remainder(shape)-penalty;
    }
  }
  return log ? v : std::exp(v);
}
inline double pnaka(double q,double shape,double scale,bool lower_tail=true,bool log_p=false) {
  if (!naka_valid(shape,scale) || std::isnan(q)) return special::kNaN;
  double v;
  if (q<=0) v=lower_tail ? special::kNegInf : 0;
  else if (std::isinf(q)) v=lower_tail ? 0 : special::kNegInf;
  else if(shape>=16) {
    int exponent=0;
    const double mantissa=std::frexp(q,&exponent), squared=mantissa*mantissa;
    const double scaled_scale=std::scalbn(scale,-2*exponent);
    double lr;
    if(scaled_scale>0 && squared>=scaled_scale*0.5 && squared<=scaled_scale*2)
      lr=std::log1p(libm::fma(mantissa,mantissa,-scaled_scale)/scaled_scale);
    else if(scaled_scale>=std::numeric_limits<double>::min() && std::isfinite(scaled_scale))
      lr=std::log(squared)-std::log(scaled_scale);
    else lr=2*std::log(q)-std::log(scale);
    const double root=std::sqrt(shape), w=root*lr;
    const auto tails=special::tails_from_log(special::gamma_centered::log_tail(w,1/root),w<0);
    return special::tail_probability(tails,lower_tail,log_p);
  }
  else {
    const double lx=2*std::log(q)+std::log(shape)-std::log(scale);
    if (lx < -700) {
      const double below=shape*lx-(shape<=1.0/32?special::lgamma1p(shape):special::lgamma(shape+1));
      v=lower_tail ? below : special::log1mexp(below);
    }
    else v=naka_logtail(std::exp(lx),shape,lower_tail);
  }
  return log_p ? v : std::exp(v);
}
inline double qnaka(double p,double shape,double scale,bool lower_tail=true,bool log_p=false) {
  if (!naka_valid(shape,scale) || std::isnan(p) || (log_p ? p>0 : p<0 || p>1)) return special::kNaN;
  if (p==(log_p ? special::kNegInf : 0)) return lower_tail ? 0 : special::kPosInf;
  if (p==(log_p ? 0 : 1)) return lower_tail ? special::kPosInf : 0;
  // X^2=G*scale/shape. Squares may leave the binary64 range, logs do not.
  namespace two = special::compensated_log;
  const auto lg=special::gamma_inverse::log_quantile(
      special::gamma_inverse::target(p,lower_tail,log_p),{shape,0});
  const auto square=two::add(lg,two::add(special::gamma_inverse::natural_log({scale,0}),
      two::negative(special::gamma_inverse::natural_log({shape,0}))));
  return special::gamma_inverse::scaled_exponential(1,{0.5*square.high,0.5*square.low});
}
template <typename Rng>
inline double rnaka(Rng &rng,double shape,double scale) {
  if (!naka_valid(shape,scale)) return special::kNaN;
  return std::sqrt(rng.rgamma(shape,1))*std::exp(0.5*(std::log(scale)-std::log(shape)));
}
}
}
