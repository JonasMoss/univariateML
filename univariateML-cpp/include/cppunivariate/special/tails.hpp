// Contract, retained choices, evidence and known numerical limitations:
// dev/research/evaluations/2026-10-31-step7-routines.md (repository root).
// Tail-accurate d/p/q rules: compute the smaller tail directly in log space;
// derive its complement with log1mexp, never 1-p near p=1. Quantiles use
// the accurate log tail, including log inputs -1e4 and below; do not first
// exponentiate them. Handle p=0/1 (log p=-Inf/0) at support endpoints.
// Discrete quantiles use discrete_reached below for left-continuity fuzz.
// They return the first adjusted crossing on the integer lattice while
// k <= 2^53; beyond, the exact crossing on the representable doubles, or the
// double just before it where the fuzz allows (discrete_nearest).
// NaN only for invalid input or a failed CDF evaluation.
// Preserve logarithms of underflowed intermediates analytically when needed.
// Double only: guard range with log-space algebra; CPPUNIV_EXTENDED_REAL equals
// double on some CRAN platforms. Extended precision may improve rounding,
// but must never be required to keep an intermediate in range.
// Example: Lomax log_upper=-kappa*log1p_product(lambda,x);
// q=expm1(-log_upper/kappa)/lambda (guard intermediate overflow).
#pragma once
#include "../core/libm.hpp"
#include "../core/precision.hpp"
#include "constants.hpp"
#include "gamma_centered.hpp"
#include <cmath>
#include <algorithm>
#include <array>

namespace cppunivariate {
namespace special {

// Domain x <= 0; endpoints -Inf -> 0, 0 -> -Inf; invalid -> NaN.
template <typename Real>
inline auto log1mexp(Real x) -> decltype(std::log(x)) {
  if (!(x <= 0.0)) return kNaN;
  return x > -0.69314718055994530942 ? std::log(-std::expm1(x))
                                     : std::log1p(-libm::exp(x));
}
inline double log_sum_exp(double x, double y) {
  if (std::isnan(x) || std::isnan(y)) return kNaN;
  if (x == kPosInf || y == kPosInf) return kPosInf;
  if (x == kNegInf) return y;
  if (y == kNegInf) return x;
  const double hi = x > y ? x : y;
  return hi + std::log1p(libm::exp(-std::fabs(x-y)));
}
// log(exp(x)-exp(y)); equal finite inputs (also -Inf) give -Inf.
// Inf-Inf and y>x are undefined.
inline double log_diff_exp(double x, double y) {
  if (std::isnan(x) || std::isnan(y) || y > x || y == kPosInf) return kNaN;
  if (x == y) return kNegInf;
  if (y == kNegInf || x == kPosInf) return x;
  return x + log1mexp(y-x);
}
// log(-log(1-exp(x))) without underflowing exp(x). The omitted relative
// correction below -36 is < 1.2e-16. Domain x <= 0; -Inf -> -Inf,
// 0 -> +Inf; invalid -> NaN.
template <typename Real>
inline auto log_neg_log1mexp(Real x) -> decltype(std::log(x)) {
  if (!(x <= 0.0)) return kNaN;
  return x < -36.0 ? x : std::log(-log1mexp(x));
}

// Positive finite factors (zero/infinity also obey their usual limits).
// Keep the product in log space when multiplication overflows.
inline double log1p_product(double a, double b) {
  if (b > 1.0 && a >= std::numeric_limits<double>::max() / b)
    return std::log(a) + std::log(b);
  return std::log1p(a * b);
}
// log(log(1+a*b)), retaining a product below the subnormal range.
inline double log_log1p_product(double a, double b) {
  const double product = a * b;
  return product < std::numeric_limits<double>::min()
      ? std::log(a) + std::log(b) : std::log(log1p_product(a, b));
}
// Standardization with finite location and positive finite scale. If the
// subtraction overflows, the operands have opposite signs: dividing first
// avoids that overflow without introducing cancellation or Inf-Inf.
inline double scaled_difference(double x, double location, double scale) {
  if (!std::isfinite(x)) return x;
  const double difference = x - location;
  return std::isfinite(difference) ? difference / scale
                                 : x / scale - location / scale;
}

// Probability minus one half, for quantiles near the median. The low part
// of log(2) retains the offset of a rounded log(0.5) input from the true median.
// Do not use this centered representation to reconstruct extreme tails.
inline double probability_minus_half(double p, bool lower_tail, bool log_p) {
  const double offset = log_p ? 0.5 * std::expm1(
      (p + 0.69314718055994528623) + 2.3190468138462995584e-17) : p - 0.5;
  return lower_tail ? offset : -offset;
}

// Preserve relative differences near equal positive arguments. Elsewhere a
// normal quotient avoids cancelling two large logarithms.
inline double log_positive_ratio(double a, double b) {
  if (a > b * 0.5 && a * 0.5 < b) return std::log1p((a-b)/b);
  const double ratio = a / b;
  return std::isnormal(ratio) ? std::log(ratio) : std::log(a)-std::log(b);
}
// log(a*b) for positive finite factors, retaining the product's rounding
// error where the logarithm itself nearly cancels.
inline double log_product(double a, double b) {
  const double product = a * b;
  if (!std::isnormal(product)) return std::log(a) + std::log(b);
  if (std::abs(product-1) < 0.5)
    return std::log1p((product-1) + libm::fma(a, b, -product));
  return std::log(product);
}

// Powers and exponentials without the exp(sum of logs) detour, which turns
// one ulp in a logarithm L into about |L| ulps of the result. Each helper
// restores the first-order effect of rounding its quotient. A result outside
// the normal range uses logarithms, so callers can still rescue it there.
//
// (a/b)^k for positive finite a, b and finite k.
inline double ratio_power(double a, double b, double k) {
  // An exact rescaling keeps the quotient's residual above the subnormals.
  if (a < 0x1p-900 && b < 0x1p-900) { a *= 0x1p200; b *= 0x1p200; }
  const double ratio = a / b;
  if (std::isnormal(ratio)) {
    const double low = libm::fma(-ratio, b, a) / b / ratio;
    const double value = libm::pow(ratio, k);
    const double result = libm::fma(value, std::expm1(k * low), value);
    // A large correction would cancel against value; the logs do not.
    if (std::abs(k * low) < 0.5 && std::isnormal(value) && std::isnormal(result)) return result;
  }
  return libm::exp(k * log_positive_ratio(a, b));
}
// x^(1/k) for positive finite x and nonzero finite k.
inline double root_power(double x, double k) {
  const double inverse = 1 / k;
  if (std::isnormal(inverse)) {
    const double low = libm::fma(-inverse, k, 1.0) / k;
    const double value = libm::pow(x, inverse);
    const double result = libm::fma(value, std::expm1(low * std::log(x)), value);
    if (std::isnormal(result)) return result;
  }
  return libm::exp(std::log(x) / k);
}
// exp(a/b) for finite a and nonzero finite b.
inline double exp_quotient(double a, double b) {
  const double v = a / b, value = libm::exp(v);
  if (!std::isnormal(value) || !std::isnormal(v)) return value;
  return libm::fma(value, libm::fma(-v, b, a) / b, value);
}
// scale*exp(v), falling back to log(scale)+v outside the normal range.
inline double scaled_exp(double scale, double v) {
  const double w = libm::exp(v), result = scale * w;
  return std::isnormal(w) && std::isnormal(result) ? result : libm::exp(std::log(scale) + v);
}
// E^(-1/k)-1 for a tail E supplied as log_E and, when natural, as E itself.
inline double root_excess(double E, double log_E, bool natural, double k) {
  const double v = -log_E / k;
  if (v < 1) return std::expm1(v);
  return (natural ? root_power(E, -k) : exp_quotient(-log_E, k)) - 1;
}
// (1+u)^(-k) for positive finite u, with the rounding of 1+u restored.
inline double power_tail_exp(double u, double k) {
  const double s = 1 + u, low = u > 1 ? 1 - (s - u) : u - (s - 1);
  const double value = libm::pow(s, -k), correction = -k * low / s;
  if (!(std::abs(correction) < 0.5) || !std::isnormal(value)) return libm::exp(-k * std::log1p(u));
  return libm::fma(value, std::expm1(correction), value);
}
// Low part of an addition (FastTwoSum with magnitude ordering).
inline double addition_residual(double a, double b, double sum) {
  return std::abs(a)>=std::abs(b) ? (a-sum)+b : (b-sum)+a;
}
// Keep the center location+scale before forming a concentrated log ratio.
inline double log_shifted_positive_ratio(double x, double location, double scale) {
  const double center=location+scale;
  if (std::isfinite(center)) {
    const double delta=x-center;
    if (std::abs(delta)<=scale*0.5) {
      const double low=addition_residual(location,scale,center);
      return std::log1p((delta-low)/scale);
    }
  }
  const double difference=x-location;
  return std::isfinite(difference) ? log_positive_ratio(difference,scale)
      : log_positive_ratio(x/2-location/2,scale)+0.69314718055994530942;
}
inline double shifted_scaled_exp(double location, double scale, double displacement) {
  const double center=location+scale;
  const double offset=std::expm1(displacement);
  if (displacement>=-0.6931471805599453 && std::isfinite(center) && std::isfinite(offset))
    return libm::fma(scale,offset,center)+addition_residual(location,scale,center);
  return location+libm::exp(std::log(scale)+displacement);
}
// Do not underflow log_power/power before multiplying by a huge scale.
inline double shifted_scaled_power_quantile(double location,double scale,
                                            double log_power,double power) {
  const double displacement=log_power/power;
  if (std::isfinite(displacement) && std::expm1(displacement)==displacement) {
    const double center=location+scale;
    if (std::isfinite(center)) {
      const double low=addition_residual(location,scale,center);
      if (log_power==0) return center+low;
      const double ratio=scale/power;
      if (ratio>=std::numeric_limits<double>::min() && std::isfinite(ratio))
        return libm::fma(ratio,log_power,center)+low;
      const double offset=std::copysign(libm::exp(std::log(scale)+std::log(std::abs(log_power))-std::log(power)),log_power);
      return (center+offset)+low;
    }
  }
  return shifted_scaled_exp(location,scale,displacement);
}
// offset is p-1/2; preserve a small result when finite endpoints cancel.
inline double centered_interval_quantile(double lo, double hi, double offset) {
  const double a=lo*0.5, b=hi*0.5, center=a+b, radius=b-a;
  const double low=addition_residual(a,b,center);
  const double radius_low=addition_residual(b,-a,radius);
  const double value=libm::fma(radius,2*offset,center)+(low+radius_low*(2*offset));
  return std::isnan(value)?value:std::max(lo,std::min(hi,value));
}
// Stable log(1+exp(x)) and its logarithm, including underflowed exp(x).
inline double softplus(double x) {
  return x > 0.0 ? x + std::log1p(libm::exp(-x)) : std::log1p(libm::exp(x));
}
inline double log_softplus(double x) {
  return x < -36.0 ? x : std::log(softplus(x));
}
// log(log(1+exp(a*b))), with a positive. A large positive product may
// overflow even when a later shape factor rescues the resulting hazard.
inline double log_softplus_product(double a, double b) {
  // Guard before multiplying: GCC 15 can infer b=Inf in an a*b==Inf
  // branch after inlining a finite-a check, losing the finite log(b).
  // In this range softplus(a*b) rounds to a*b even at the finite boundary.
  if (b > 1.0 && a >= std::numeric_limits<double>::max() / b)
    return std::log(a) + std::log(b);
  return log_softplus(a*b);
}
// log(expm1(exp(lv))) without forming an overflowing or underflowing expm1.
inline double log_expm1_from_log(double lv) {
  if (lv < -36.0) return lv;
  const double v = libm::exp(lv);
  return v == kPosInf ? v : v + log1mexp(-v);
}

// Logarithm of a distance, even when the subtraction overflows.
// Student location/scale and standardized-GED tails use this before scaling.
inline double log_abs_difference(double x, double location) {
  const double d=x-location;
  return std::isfinite(d) ? std::log(std::abs(d))
      : std::log(std::abs(x/2-location/2))+std::log(2.0);
}

// shape*(x-location)/scale without an intermediate leaving the double range.
// Only a value outside the normal range takes the significand route.
inline double support_offset(double x, double location, double scale, double shape) {
  const double z = scaled_difference(x, location, scale), plain = shape * z;
  if (shape == 0 || x == location) return 0;
  if (!std::isfinite(x)) return plain;
  if (std::isnormal(z) && std::isnormal(plain)) return plain;
  const double d = x - location;
  const bool halved = !std::isfinite(d);
  int ed = 0, es = 0, ec = 0;
  const double md = std::frexp(halved ? x/2 - location/2 : d, &ed);
  const double ms = std::frexp(shape, &es), mc = std::frexp(scale, &ec);
  return std::ldexp(ms * md / mc, ed + es - ec + (halved ? 1 : 0));
}
// (scale + shape*(x-location))/scale, retaining the subtraction residual.
// Used by GEV and GPD at finite support endpoints. Where the difference, the
// product or the scale is extreme, the same sum is formed on the exponent of
// the scale: exact rescaling keeps the sign, hence the support, exact.
inline double support_residual(double x, double location, double scale, double shape) {
  if (shape == 0) return 1;
  double d = x-location;
  if (!std::isfinite(d) && !std::isfinite(x)) return shape*d;
  if (std::abs(shape*d) < 1e290 && scale > 1e-250 && scale < 1e290) {
    const double v = d-x;
    const double error = (x-(d-v))-(location+v);
    return (libm::fma(shape,d,scale)+shape*error)/scale;
  }
  int ed = 0, es = 0, ec = 0, halved = 0;
  if (!std::isfinite(d)) { x /= 2; location /= 2; d = x-location; halved = 1; }
  const double v = d-x, error = (x-(d-v))-(location+v);
  const double md = std::frexp(d, &ed), ms = std::frexp(shape, &es), mc = std::frexp(scale, &ec);
  const int k = ed + es - ec + halved;
  if (md == 0 || k < -200) return 1;
  if (k > 1020) return std::copysign(kPosInf, ms*md);
  return (libm::fma(ms, std::ldexp(md, k), mc) + ms*std::ldexp(error, k-ed))/mc;
}
// log(1+shape*z)/shape for z=(x-location)/scale, continued to z at shape=0.
// The caller has checked that the support residual is positive.
inline double support_log_ratio(double x, double location, double scale, double shape) {
  if (shape == 0) return scaled_difference(x, location, scale);
  const double v = support_offset(x, location, scale, shape);
  if (std::abs(v) < 1e-8) return scaled_difference(x, location, scale)*(1-v/2+v*v/3);
  if (std::abs(v) < 0.5) return std::log1p(v)/shape;
  const double residual = support_residual(x, location, scale, shape);
  return (std::isfinite(residual) ? std::log(residual)
      : std::log(std::abs(shape)) + log_abs_difference(x, location) - std::log(scale))/shape;
}
// location-scale/shape, whose quotient alone may overflow.
inline double support_endpoint(double location, double scale, double shape) {
  const double width = scale/shape;
  return std::isfinite(width) ? location-width : 4*(location/4-(scale/4)/shape);
}

struct LogTails {
  double lower;
  double upper;
  bool valid;
};
inline LogTails tails_from_log(double log_tail, bool lower_tail) {
  if (!(log_tail <= 0.0)) return {kNaN, kNaN, false};
  const double other = log1mexp(log_tail);
  return lower_tail ? LogTails{log_tail, other, true}
                    : LogTails{other, log_tail, true};
}
// One tail is exp(-h). Keep log(h) until choosing the smaller tail so a
// tiny shape/hazard can still supply an accurate log complement.
inline LogTails tails_from_log_hazard(double log_h, bool exp_tail_lower) {
  return log_h < -36.0 ? tails_from_log(log_h, !exp_tail_lower)
                      : tails_from_log(-libm::exp(log_h), exp_tail_lower);
}
// One tail is E=exp(-h), supplied with its hazard h. log_h is read only when
// h itself is below the normal range.
inline double hazard_probability(double h, double E, double log_h,
                                 bool exp_tail_lower, bool lower_tail, bool log_p) {
  if (lower_tail == exp_tail_lower) return log_p ? -h : E;
  if (h < std::numeric_limits<double>::min()) return log_p ? log_h : libm::exp(log_h);
  if (h <= 0.69314718055994530942) return log_p ? std::log(-std::expm1(-h)) : -std::expm1(-h);
  return log_p ? std::log1p(-E) : 1 - E;
}
// Supply both accurately computed logs, or construct them from the smaller
// tail with tails_from_log. This function never subtracts probabilities.
inline double tail_probability(const LogTails &tails, bool lower_tail, bool log_p) {
  if (!tails.valid) return kNaN;
  const double lp = lower_tail ? tails.lower : tails.upper;
  return log_p ? lp : libm::exp(lp);
}
// The same choice from the smaller tail on its natural, normal scale.
inline double small_tail_probability(double small, bool small_lower,
                                     bool lower_tail, bool log_p) {
  if (small_lower == lower_tail) return log_p ? std::log(small) : small;
  return log_p ? std::log1p(-small) : 1 - small;
}
// Natural smaller tail of a quantile input, never by way of log(p). The
// subtraction is exact because it is reached only for p>=1/2.
inline double smaller_probability(double p, bool small_lower, bool lower_tail, bool log_p) {
  if (small_lower == lower_tail) return log_p ? libm::exp(p) : p;
  return log_p ? -std::expm1(p) : 1 - p;
}
// No support/rounding semantics here: discrete callers still own flooring
// and smallest-support-point inversion, continuous callers own endpoints.
inline LogTails quantile_log_tails(double p, bool lower_tail, bool log_p) {
  if (log_p) return tails_from_log(p, lower_tail);
  if (!(p >= 0.0 && p <= 1.0)) return {kNaN, kNaN, false};
  const double lp = std::log(p);
  const double lq = std::log1p(-p);
  return lower_tail ? LogTails{lp, lq, true} : LogTails{lq, lp, true};
}


// log Gamma(x+u)/Gamma(x+v), with positive shifted arguments.
// Stirling through z^-11 at z>=16; omitted term < 3e-17 per gamma.
// Small relative shifts use a series for z*log1p(h/z)-h, avoiding
// subtraction and retaining the limiting power law at DBL_MAX.
inline double log_gamma_ratio(double x, double u, double v) {
  double z=x+v, h=u-v, correction=0;
  if (!(z>0) || !(x+u>0) || !std::isfinite(z) || !std::isfinite(h)) return kNaN;
  // At most 16 unit shifts put positive arguments in the Stirling range.
  // Cancellation in z+h can otherwise leave a huge z stuck below that test.
  for (int i=0; (z<16.0 || z+h<16.0) && i<17; ++i) {
    if (z+1==z || !(z+h>0)) return kNaN;
    correction+=std::log(z)-std::log(z+h); z+=1.0;
  }
  if (z<16.0 || z+h<16.0) return kNaN;
  const auto remainder=[](double y) {
    const double t=1.0/y, t2=t*t;
    return t*(1.0/12-t2*(1.0/360-t2*(1.0/1260-t2*(1.0/1680-t2*(1.0/1188-t2*691.0/360360)))));
  };
  const double t=h/z, l=std::log1p(t);
  double residual;
  if(std::abs(t)<0.01) {
    double power=t, total=0;
    for(int j=2;j<=12;++j) {total+=(j%2 ? 1.0 : -1.0)*power/j;power*=t;}
    residual=h*total;
  } else residual=z*l-h;
  return correction+h*std::log(z)+residual+(h-.5)*l+remainder(z+h)-remainder(z);
}

// Stirling log-gamma remainder through z^-11; the next term at z>=16
// is below 3e-17. This normalizer is used only by probability evaluation.
inline double density_stirling_remainder(double z) {
  const double t=1/z, t2=t*t;
  return t*(1.0/12-t2*(1.0/360-t2*(1.0/1260-t2*(1.0/1680-t2*(1.0/1188-t2*691.0/360360)))));
}
// shape*(u-log1p(u)), preserving shape*u^2 even if u^2 underflows.
inline double scaled_positive_deviance(double shape,double u) {
  if (std::abs(u)<=0.5) {
    // Finite Taylor polynomial: remainder <= |u|^65/(66*(1-|u|)).
    double coefficient=1.0/66;
    for (int j=65;j>=2;--j) coefficient=1.0/j-u*coefficient;
    return ((shape*u)*u)*coefficient;
  }
  return shape*(u-std::log1p(u));
}
inline double gamma_log_density_positive(double x,double shape,double scale) {
  const double lx=std::log(x);
  if (shape<16)
    return shape*log_positive_ratio(x,scale)-lx-x/scale-libm::lgamma(shape);
  int scale_exponent=0, shape_exponent=0;
  const double ms=std::frexp(scale,&scale_exponent);
  const double mk=std::frexp(shape,&shape_exponent);
  const double mean=ms*mk, low=libm::fma(ms,mk,-mean);
  const double normalized=std::scalbn(x,-(scale_exponent+shape_exponent));
  double penalty;
  if (normalized>=mean*0.5 && normalized<=mean*2) {
    const double u=((normalized-mean)-low)/mean;
    penalty=scaled_positive_deviance(shape,u);
  } else {
    if (std::isinf(normalized)) return kNegInf;
    const double lr=normalized>=std::numeric_limits<double>::min()
        ? std::log(normalized)-std::log(mean)
        : lx-std::log(scale)-std::log(shape);
    penalty=shape*(std::expm1(lr)-lr);
  }
  return 0.5*std::log(shape)-lx-0.91893853320467274178
      -density_stirling_remainder(shape)-penalty;
}

// Positive beta normalizer without subtracting large log gamma values.
// The shifted gamma ratio bounds its Stirling remainder by 3e-17.
inline double log_beta_positive(double a, double b) {
  if (!(a>0 && b>0 && std::isfinite(a) && std::isfinite(b))) return kNaN;
  if (a==1) return -std::log(b);
  if (b==1) return -std::log(a);
  const double small=std::min(a,b), large=std::max(a,b);
  if (small<16) return libm::lgamma(small)-log_gamma_ratio(large,small,0);
  const auto remainder=[](double y) {
    const double t=1.0/y, t2=t*t;
    return t*(1.0/12-t2*(1.0/360-t2*(1.0/1260-t2*(1.0/1680-t2*(1.0/1188-t2*691.0/360360)))));
  };
  const double logsum=std::log(large)+std::log1p(small/large);
  return -(a-.5)*std::log1p(b/a)-(b-.5)*std::log1p(a/b)
      -.5*logsum+0.91893853320467274178
      +remainder(a)+remainder(b)-remainder(a+b);
}

// Exact expansion of x*(a+b)-a, apart from underflowed low products.
// All products are bounded by one after power-of-two normalization.
inline double beta_center_residual(double x,double a,double b) {
  const double p=x*a, q=x*b;
  const std::array<double,5> terms{{p,libm::fma(x,a,-p),q,libm::fma(x,b,-q),-a}};
  std::array<double,6> expansion{};
  std::size_t length=0;
  for (double term:terms) {
    double carry=term;
    for (std::size_t i=0;i<length;++i) {
      const double sum=carry+expansion[i];
      expansion[i]=addition_residual(carry,expansion[i],sum);
      carry=sum;
    }
    expansion[length++]=carry;
  }
  double value=0;
  for (std::size_t i=0;i<length;++i) value+=expansion[i];
  return value;
}
inline double beta_log_density_positive(double x,double a,double b) {
  const double lx=std::log(x), ly=std::log1p(-x);
  if (a<16 || b<16)
    return (a-1)*lx+(b-1)*ly-log_beta_positive(a,b);
  int ea=0, eb=0;
  std::frexp(a,&ea);std::frexp(b,&eb);
  const int exponent=std::max(ea,eb);
  const double na=std::scalbn(a,-exponent), nb=std::scalbn(b,-exponent);
  const double delta=beta_center_residual(x,na,nb);
  const double u=delta/na, v=-delta/nb;
  const double logsum=std::log(std::max(a,b))+std::log1p(std::min(a,b)/std::max(a,b));
  const double first=std::abs(u)<=0.5 ? scaled_positive_deviance(a,u)
      : a*(u-(lx+logsum-std::log(a)));
  const double second=std::abs(v)<=0.5 ? scaled_positive_deviance(b,v)
      : b*(v-(ly+logsum-std::log(b)));
  const double normalizer=0.5*(std::log(a)+std::log(b)-logsum)-0.91893853320467274178
      -density_stirling_remainder(a)-density_stirling_remainder(b)+density_stirling_remainder(a+b);
  return normalizer-lx-ly-first-second;
}

inline double log_positive_distance(double hi,double lo) {
  const double d=hi-lo;
  return std::isfinite(d)?std::log(d):std::log(hi*0.5-lo*0.5)+0.6931471805599453;
}
// Log coordinates of (x-lo)/(hi-lo), retaining a tiny distance to an edge.
inline LogTails interval_log_coordinates(double x,double lo,double hi) {
  double left=x-lo, right=hi-x;
  if(!std::isfinite(left) || !std::isfinite(right)) {
    left=x*0.5-lo*0.5;right=hi*0.5-x*0.5;
  }
  if(left<=right) {
    const double ratio=left/right;
    const double lr=ratio>=std::numeric_limits<double>::min() ? std::log(ratio)
        : log_positive_distance(x,lo)-log_positive_distance(hi,x);
    const double upper=-std::log1p(ratio);
    return {lr+upper,upper,true};
  }
  const double ratio=right/left;
  const double lr=ratio>=std::numeric_limits<double>::min() ? std::log(ratio)
      : log_positive_distance(hi,x)-log_positive_distance(x,lo);
  const double lower=-std::log1p(ratio);
  return {lower,lr+lower,true};
}
inline double affine_beta_log_density_positive(double x,double a,double b,double lo,double hi) {
  const double width_log=log_positive_distance(hi,lo);
  const auto coordinates=interval_log_coordinates(x,lo,hi);
  if(a<16 || b<16)
    return (a-1)*coordinates.lower+(b-1)*coordinates.upper-log_beta_positive(a,b)-width_log;
  int ea=0,eb=0,ex=0;
  std::frexp(a,&ea);std::frexp(b,&eb);
  const int shape_exponent=std::max(ea,eb);
  const double na=std::scalbn(a,-shape_exponent), nb=std::scalbn(b,-shape_exponent);
  std::frexp(std::max(std::abs(x),std::max(std::abs(lo),std::abs(hi))),&ex);
  const double nx=std::scalbn(x,-ex), nl=std::scalbn(lo,-ex), nh=std::scalbn(hi,-ex);
  const std::array<double,4> first{{na,nb,-nb,-na}}, second{{nx,nx,nl,nh}};
  std::array<double,9> expansion{};
  std::size_t length=0;
  for(std::size_t k=0;k<4;++k) {
    const double product=first[k]*second[k];
    const std::array<double,2> pieces{{product,libm::fma(first[k],second[k],-product)}};
    for(double piece:pieces) {
      double carry=piece;
      for(std::size_t i=0;i<length;++i) {
        const double sum=carry+expansion[i];
        expansion[i]=addition_residual(carry,expansion[i],sum);carry=sum;
      }
      expansion[length++]=carry;
    }
  }
  double delta=0;
  for(std::size_t i=0;i<length;++i) delta+=expansion[i];
  delta/=(nh-nl);
  const double u=delta/na, v=-delta/nb;
  const double logsum=std::log(std::max(a,b))+std::log1p(std::min(a,b)/std::max(a,b));
  const double p=std::abs(u)<=0.5?scaled_positive_deviance(a,u)
      : a*(u-(coordinates.lower+logsum-std::log(a)));
  const double q=std::abs(v)<=0.5?scaled_positive_deviance(b,v)
      : b*(v-(coordinates.upper+logsum-std::log(b)));
  const double constant=0.5*(std::log(a)+std::log(b)-logsum)-0.91893853320467274178
      -density_stirling_remainder(a)-density_stirling_remainder(b)+density_stirling_remainder(a+b);
  return constant-coordinates.lower-coordinates.upper-width_log-p-q;
}

// Positive discrete series, scaled by its first term. ratio_bound(k) bounds
// every subsequent ratio; stop only when the geometric remainder is <= 2e-16
// of the accumulated sum. Used by Poisson, NB, binomial and truncated laws.
template <typename Ratio, typename Bound>
inline double log_series(double first, double k, Ratio ratio, Bound ratio_bound) {
  if (first == kNegInf) return first;
  double term=1.0, total=1.0;
  for (int i=0; i<1000000; ++i) {
    const double r=ratio(k), bound=ratio_bound(k);
    if (bound < 1.0 && term*bound <= 2e-16*total*(1.0-bound))
      return first+std::log(total);
    term*=r; total+=term;
    const double next=k+1.0;
    if (next==k) {
      // At enormous counts the ratios are constant to binary64 precision.
      return bound<1.0 ? first+std::log(total+term*r/(1.0-r)) : kNaN;
    }
    k=next;
  }
  return kNaN;
}
// The binary64 value of -log(2) lies strictly above the exact logarithm.
// Preserve that side of an exact half-probability jump after log rounding.
inline LogTails discrete_log_tails(double p,bool lower,bool log) {
  LogTails t=quantile_log_tails(p,lower,log);
  if(log && p==-0.69314718055994530942) {
    if(lower) t.upper=std::nextafter(t.upper,kNegInf);
    else t.lower=std::nextafter(t.lower,kNegInf);
  }
  return t;
}
// A reached predicate returns -1 on evaluation failure, 0 below the jump,
// and 1 at/above it. Bounds are integer-valued doubles. In exact arithmetic
// flooring a midpoint leaves width <= ceil(width/2). The largest finite
// binary64 bracket has width < 2^(max_exponent+1), so max_exponent+3
// halvings suffice to reach unit width or adjacent representable bounds.
// The checked invariant reached(lo)==0, reached(hi)==1 then certifies hi
// on the integer lattice up to 2^53 and the binary64 lattice beyond it.
template <typename Reached>
inline double discrete_bisect(double lo, double hi, Reached reached) {
  if (!std::isfinite(lo) || !std::isfinite(hi) || !(lo<hi)) return kNaN;
  if (reached(lo)!=0 || reached(hi)!=1) return kNaN;
  for (int i=0; i<std::numeric_limits<double>::max_exponent+3; ++i) {
    if (hi-lo<=1 || std::nextafter(lo,hi)==hi) return hi;
    const double width=hi-lo;
    const double mid=std::floor(std::isfinite(width) ? lo+width*.5 : lo*.5+hi*.5);
    if (!(mid>lo && mid<hi)) return kNaN;
    const int hit=reached(mid);
    if (hit<0) return kNaN;
    if (hit) hi=mid; else lo=mid;
  }
  return kNaN;
}
// Expand an unbounded nonnegative support at most max_exponent+1 times:
// hi starts >= 1 and doubles, with a final clamped evaluation at DBL_MAX.
template <typename Reached>
inline double discrete_search(double minimum, double maximum, Reached reached) {
  const int first=reached(minimum);
  if (first<0) return kNaN;
  if (first) return minimum;
  double lo=minimum, hi=std::isfinite(maximum) ? maximum : std::max(1.0,minimum+1.0);
  for (int i=0; i<std::numeric_limits<double>::max_exponent+1; ++i) {
    const int hit=reached(hi);
    if (hit<0) return kNaN;
    if (hit) return discrete_bisect(lo,hi,reached);
    if (std::isfinite(maximum)) return kNaN;
    if (hi==std::numeric_limits<double>::max())
      return reached(kPosInf)==1 ? kPosInf : kNaN;
    lo=hi;
    hi=hi>=std::numeric_limits<double>::max()/2 ? std::numeric_limits<double>::max() : hi*2;
  }
  return kNaN;
}
// Two-sided integer support. Expansion doubles a step >= 1, at most
// max_exponent+2 times in either direction, clamping before overflow.
template <typename Reached>
inline double discrete_signed_search(double centre, double step, Reached reached) {
  if (!std::isfinite(centre) || !std::isfinite(step) || step<1) return kNaN;
  const double largest=std::numeric_limits<double>::max();
  double lo=std::floor(centre), hi=lo, delta=step;
  bool bracketed=false;
  for (int i=0; i<std::numeric_limits<double>::max_exponent+2; ++i) {
    const int hit=reached(lo);
    if (hit<0) return kNaN;
    if (!hit) {bracketed=true;break;}
    if (lo==-largest)
      return reached(kNegInf)==0 ? lo : kNaN;
    hi=lo;
    const double next=std::floor(lo-delta);
    const double candidate=next>=lo ? std::nextafter(lo,-largest) :
                           std::isfinite(next) ? next : -largest;
    if (!(candidate<lo)) return kNaN;
    lo=candidate;
    delta=delta>=largest/2 ? largest : delta*2;
  }
  if (!bracketed) return kNaN;
  delta=step;bracketed=false;
  for (int i=0; i<std::numeric_limits<double>::max_exponent+2; ++i) {
    const int hit=reached(hi);
    if (hit<0) return kNaN;
    if (hit) {bracketed=true;break;}
    if (hi==largest)
      return reached(kPosInf)==1 ? kPosInf : kNaN;
    lo=hi;
    const double next=std::ceil(hi+delta);
    const double candidate=next<=hi ? std::nextafter(hi,largest) :
                           std::isfinite(next) ? next : largest;
    if (!(candidate>hi)) return kNaN;
    hi=candidate;
    delta=delta>=largest/2 ? largest : delta*2;
  }
  return bracketed ? discrete_bisect(lo,hi,reached) : kNaN;
}
// Left-continuity comparison shared by every discrete quantile. On the
// supplied scale, e=64*DBL_EPSILON: linear lower uses p*(1-e), upper
// uses p*(1+e) only if 1-p>4*e (R's guard against crossing one).
// Log lower uses p*(1+e), log upper p*(1-e); at -DBL_MAX leave the
// lower target finite instead of overflowing. Endpoints are handled by
// callers BEFORE fuzzing. This follows R's scale-dependent adjustment,
// with a uniform 64-epsilon factor (R 4.6 uses 8 linear / 2 log).
// A band larger than a jump may select earlier support points, however
// many the first adjusted crossing requires; never clamp it to one jump.
// That holds up to 2^53; for larger crossings see discrete_nearest.
// Subnormal linear multiplication can round back to p; log inputs retain
// their range without exponentiation. NaN CDF evaluations remain failures.
inline int discrete_reached(double value, double p, bool lower, bool log, bool fuzz=true) {
  if (std::isnan(value) || std::isnan(p)) return -1;
  if (!fuzz) return int(lower ? value>=p : value<=p);
  constexpr double e=64*std::numeric_limits<double>::epsilon();
  double target=p;
  if (log) {
    if (lower) {
      if (p > -std::numeric_limits<double>::max()/(1+e)) target=p*(1+e);
    } else target=p*(1-e);
  } else if (lower) target=p*(1-e);
  else if (1-p>4*e) target=p*(1+e);
  return int(lower ? value>=target : value<=target);
}
// The adjusted crossing q is the answer while the exact (unadjusted) crossing
// is at most 2^53 in magnitude. Beyond, one adjustment can span thousands of
// doubles, so the answer is the exact crossing, or the double just before it
// when that one is inside the band and its probability is nearer to p. This
// still absorbs a rounded p at a jump. value(x) is the supplied tail and scale.
// The adjustment only moves answers down, so the search runs up from q in
// doubling steps, then bisects: at most 2*max_exponent+12 evaluations, normally
// one or two. On a flat or locally non-monotone CDF it ends at a computed
// crossing (missed at the previous double, reached here), the first one the
// doubling steps enclose. Crossings above DBL_MAX give Inf if that is reached.
// A failed evaluation gives NaN.
template <typename Value>
inline double discrete_nearest(double q, double p, bool lower, bool log, Value value) {
  constexpr double edge=9007199254740992.0;
  const double largest=std::numeric_limits<double>::max();
  if (!std::isfinite(q)) return q;
  const auto raw=[&](double x) {return discrete_reached(value(x),p,lower,log,false);};
  const int first=raw(q);
  if (first<0) return kNaN;
  if (first) return q;
  // Up to this point the exact crossing still belongs to the q rule: 2^53, or
  // the last double below -2^53 when q starts there.
  const bool negative=q<-edge;
  const double stop=negative ? -edge-2 : edge;
  double lo=q, hi=q, step=std::max(1.0,std::nextafter(std::abs(q),kPosInf)-std::abs(q));
  for (int i=0; i<std::numeric_limits<double>::max_exponent+3; ++i) {
    if (lo==largest) {
      const int end=raw(kPosInf);
      return end==1 ? kPosInf : kNaN;
    }
    if (negative && lo==stop) return q;
    hi=std::min(largest,lo+step);
    if (!(hi>lo)) hi=std::nextafter(lo,largest);
    if (lo<stop) hi=std::min(hi,stop);
    const int hit=raw(hi);
    if (hit<0) return kNaN;
    if (hit) break;
    lo=hi;step=step>=largest/2 ? largest : step*2;
  }
  if (!negative && hi<=edge) return q;
  const double x=discrete_bisect(lo,hi,raw);
  if (!std::isfinite(x)) return x;
  const double previous=x-1<x ? x-1 : std::nextafter(x,-largest);
  const double at=value(x), before=value(previous);
  return discrete_reached(before,p,lower,log)==1 && std::abs(before-p)<std::abs(at-p) ? previous : x;
}
// First adjusted crossing on the integer / representable-double lattice.
template <typename Tails>
inline double discrete_quantile(const LogTails &target, double minimum,
                                double maximum, Tails tails, double p=kNaN,
                                bool input_lower=true, bool input_log=true, bool fuzz=true) {
  if (!target.valid) return kNaN;
  if (target.lower==kNegInf) return minimum;
  if (target.upper==kNegInf) return maximum;
  const bool supplied=!std::isnan(p);
  const bool lower=supplied && fuzz ? input_lower : target.lower<target.upper;
  const bool log=supplied && fuzz ? input_log : true;
  const double goal=supplied && fuzz ? p : (lower ? target.lower : target.upper);
  const double found=discrete_search(minimum,maximum,[&](double x) {
    const LogTails t=tails(x);
    if (!t.valid || std::isnan(t.lower) || std::isnan(t.upper)) return -1;
    // Samplers retain the original smaller-log-tail comparison below 2^53
    // and the supplied-scale comparison above it. Public quantiles use fuzz.
    if(!fuzz && supplied && std::abs(x)>9007199254740992.0)
      return discrete_reached(tail_probability(t,input_lower,input_log),p,input_lower,input_log,false);
    return discrete_reached(tail_probability(t,lower,log),goal,lower,log,fuzz);
  });
  if (!(supplied && fuzz)) return found;
  return discrete_nearest(found,p,lower,log,[&](double x) {return tail_probability(tails(x),lower,log);});
}

// Two-word arithmetic with elementary functions, for the coordinates that a
// final exp or power amplifies. Sums, products and quotients carry about 100
// bits. The elementary functions truncate their small series corrections to
// one word, which leaves a relative error below 2^-57. A logarithm keeps that
// relative accuracy beside its zero, and its large multiple of log(2) is exact
// to two words. Much cheaper than compensated_log's full series.
namespace two_word {
struct Number { double high, low; };
inline Number sum(double a, double b) {
  const double s = a + b, t = s - a;
  const double low = (a - (s - t)) + (b - t);
  return {s, std::isfinite(low) ? low : 0.0};
}
inline Number renormalize(double high, double low) {
  const double s = high + low;
  return {s, std::isfinite(s) ? low - (s - high) : 0.0};
}
inline Number negative(Number a) { return {-a.high, -a.low}; }
inline Number scaled(Number a, int exponent) {
  return {std::ldexp(a.high, exponent), std::ldexp(a.low, exponent)};
}
inline Number add(Number a, Number b) {
  const Number first = sum(a.high, b.high), last = sum(a.low, b.low);
  const Number middle = renormalize(first.high, first.low + last.high);
  return renormalize(middle.high, middle.low + last.low);
}
inline Number multiply(Number a, Number b) {
  const double high = a.high * b.high;
  if (!std::isfinite(high) || high == 0) return {high, 0};
  return renormalize(high, libm::fma(a.high, b.high, -high) + (a.high * b.low + a.low * b.high));
}
inline Number divide(Number a, Number b) {
  const double high = a.high / b.high;
  if (!std::isfinite(high) || high == 0) return {high, 0};
  const double residual = libm::fma(-high, b.high, a.high) + (a.low - high * b.low);
  return renormalize(high, residual / b.high);
}
inline Number root(Number a) {
  const double high = std::sqrt(a.high);
  if (!std::isfinite(high) || high == 0) return {high, 0};
  return renormalize(high, (libm::fma(-high, high, a.high) + a.low) / (2 * high));
}
inline Number log_two() { return {0.69314718055994530942, 2.3190468138462995584e-17}; }
// 2*atanh(z), |z| <= 0.172. The omitted terms are below 1e-20 relative.
inline Number twice_atanh(Number z) {
  const double t = z.high * z.high;
  double c = 1.0 / 25;
  for (const double d : {1.0/23, 1.0/21, 1.0/19, 1.0/17, 1.0/15, 1.0/13, 1.0/11,
                         1.0/9, 1.0/7, 1.0/5, 1.0/3}) c = d + t * c;
  return renormalize(2 * z.high, 2 * (z.low + z.high * t * c));
}
inline Number log(Number x) {
  if (!(x.high > 0) || !std::isfinite(x.high)) return {std::log(x.high), 0};
  int exponent = 0;
  if (std::frexp(x.high, &exponent) < 0.70710678118654752) --exponent;
  const Number m = scaled(x, -exponent);
  const Number t = twice_atanh(divide(add(sum(m.high, -1), {m.low, 0}),
                                      add(sum(m.high, 1), {m.low, 0})));
  return exponent == 0 ? t : add(multiply(log_two(), {double(exponent), 0}), t);
}
inline Number log(double x) { return log(Number{x, 0}); }
inline Number log1p(Number x) {
  if (x.high > -0.29 && x.high < 0.41) return twice_atanh(divide(x, add({2, 0}, x)));
  return log(add({1, 0}, x));
}
// exp(x)-1 as 2^exponent*(1+fraction) - 1; fraction itself when exponent is 0.
struct Exponential { int exponent; Number fraction; };
inline Exponential exponential(Number x) {
  const double k = std::floor(x.high / 0.69314718055994530942 + 0.5);
  Number r = k == 0 ? x : add(x, multiply(log_two(), {-k, 0}));
  r = {r.high * 0.125, r.low * 0.125};
  const double h = r.high;
  double c = 1.0 / 39916800;
  for (const double d : {1.0/3628800, 1.0/362880, 1.0/40320, 1.0/5040, 1.0/720,
                         1.0/120, 1.0/24, 1.0/6}) c = d + h * c;
  const Number square = multiply(r, r);
  Number e = add(r, renormalize(0.5 * square.high, 0.5 * square.low + h * h * h * c));
  for (int i = 0; i < 3; ++i) e = multiply(e, add({2, 0}, e));
  return {static_cast<int>(k), e};
}
inline Number exp(Number x) {
  if (!(std::abs(x.high) < 746)) return {libm::exp(x.high), 0};
  const Exponential e = exponential(x);
  return scaled(add({1, 0}, e.fraction), e.exponent);
}
inline Number expm1(Number x) {
  if (!(std::abs(x.high) < 746)) return {std::expm1(x.high), 0};
  if (std::abs(x.high) < 1e-40) return x;
  const Exponential e = exponential(x);
  return e.exponent == 0 ? e.fraction
      : add(scaled(add({1, 0}, e.fraction), e.exponent), {-1, 0});
}
// log(1-exp(x)) for x<0.
inline Number log1mexp(Number x) {
  return x.high > -0.69314718055994530942 ? log(negative(expm1(x)))
                                          : log1p(negative(exp(x)));
}
// log of the supplied tail, or of its complement.
inline Number log_probability(double p, bool complement, bool log_p) {
  if (!complement) return log_p ? Number{p, 0} : log(p);
  return log_p ? log1mexp({p, 0}) : log1p({-p, 0});
}
// The same tail on its natural scale.
inline Number probability(double p, bool complement, bool log_p) {
  if (!complement) return log_p ? exp(Number{p, 0}) : Number{p, 0};
  return log_p ? negative(expm1({p, 0})) : sum(1, -p);
}
// A positive quantity with its logarithm, which survives when the value
// itself leaves the normal range.
struct Positive { Number value, log; };
inline bool usable(Number x) { return x.high > 1e-280 && x.high < 1e300; }
// -log of a tail strictly between zero and one.
inline Positive hazard(double p, bool complement, bool log_p) {
  if (complement) {
    // -log(1-t) = t*(1+t/2+...) for a small supplied tail t.
    const Number l = log_p ? Number{p, 0} : log(p);
    if (l.high < -80) return {log_p ? exp(l) : Number{p, 0}, l};
  }
  const Number h = negative(log_probability(p, complement, log_p));
  // Beside h=1, measure the tail from exp(-1) so that log(h) keeps its
  // relative accuracy. A supplied log tail already does.
  if (std::abs(h.high - 1) < 0.25 && (complement || !log_p)) {
    const Number center{0.36787944117144233, -1.2428753672788363e-17};
    const Number other{0.63212055882855767, 1.2428753672788363e-17};
    Number offset;
    if (!complement) offset = add({p, 0}, negative(center));
    else if (!log_p) offset = add(other, {-p, 0});
    else offset = negative(multiply(other,
        expm1(add({p, 0}, {0.45867514538708189, 1.8138570925507325e-17}))));
    return {h, log1p(negative(log1p(divide(offset, center))))};
  }
  return {h, log(h)};
}
inline Positive quotient(Positive a, double b) {
  const Number l = add(a.log, negative(log(b)));
  const Number v = divide(a.value, {b, 0});
  return {usable(a.value) && usable(v) ? v : exp(l), l};
}
inline Positive product(Positive a, double b) {
  const Number l = add(a.log, log(b)), v = multiply(a.value, {b, 0});
  return {usable(a.value) && usable(v) ? v : exp(l), l};
}
// log(exp(v)-1).
inline Number log_expm1(Positive v) {
  if (v.log.high < -80) return v.log;
  if (v.value.high > 80) return v.value;
  return log(expm1(v.value));
}
// log(-log(1-exp(-v))).
inline Number log_neg_log1mexp(Positive v) {
  if (v.value.high > 80) return negative(v.value);
  return log(negative(v.log.high < -80 ? v.log : log1mexp(negative(v.value))));
}
// Log odds, with relative accuracy at the median.
inline Number log_odds(double p, bool lower, bool log_p) {
  const Number mass = log_p ? expm1(add({p, 0}, log_two())) : sum(2 * p, -1);
  Number odds;
  if (std::abs(mass.high) < 0.25)
    odds = log1p(divide({2 * mass.high, 2 * mass.low}, add({1, 0}, negative(mass))));
  else
    odds = add(log_probability(p, false, log_p), negative(log_probability(p, true, log_p)));
  return lower ? odds : negative(odds);
}
// location+scale*x*2^exponent, for positive finite scale. The product is formed
// from significands and the sum on a common shifted scale, so that neither an
// overflowing product that the location cancels nor a subnormal result is
// rounded more than once.
inline double affine(double location, double scale, Number x, int exponent = 0) {
  if (!std::isfinite(x.high) || x.high == 0) return location + x.high;
  int scale_exponent = 0, x_exponent = 0;
  const double m = std::frexp(scale, &scale_exponent);
  std::frexp(x.high, &x_exponent);
  const Number product = multiply({m, 0}, scaled(x, -x_exponent));
  const int n = scale_exponent + x_exponent + exponent;
  const int shift = n > 900 ? -8 : (n < -900 && std::abs(location) < 0x1p-800 ? 200 : 0);
  const Number part = scaled(product, n + shift);
  if (!std::isfinite(part.high)) return part.high;
  const Number total = add({std::ldexp(location, shift), 0}, part);
  return std::ldexp(total.high, -shift);
}
// location+scale*exp(log_power/power). The center location+scale is exact, so
// a displacement survives when the two terms nearly cancel.
inline double shifted_power(double location, double scale, Number log_power, double power) {
  const Number v = divide(log_power, {power, 0});
  if (std::isnan(v.high)) return kNaN;
  if (std::abs(v.high) < 0.3 && scale > 0x1p-900) {
    const Number center = sum(location, scale);
    if (std::isfinite(center.high)) {
      // A tiny quotient is rescaled before it can underflow.
      const Number offset = std::abs(v.high) < 1e-280
          ? multiply({std::ldexp(scale, -500), 0}, divide(scaled(log_power, 500), {power, 0}))
          : multiply({scale, 0}, expm1(v));
      return add(center, offset).high;
    }
  }
  if (!(std::abs(v.high) < 2000)) return location + (v.high > 0 ? kPosInf : 0.0);
  const Exponential e = exponential(v);
  return affine(location, scale, add({1, 0}, e.fraction), e.exponent);
}
// location+scale*(exp(shape*y)-1)/shape, continued to location+scale*y at
// shape=0. log_y serves a positive y below the normal range; -Inf if unused.
inline double shifted_box_cox(double location, double scale, Number y, Number log_y, double shape) {
  if (log_y.high > kNegInf && !usable(y)) {
    const Number l = add(log_y, log(std::abs(shape)));
    if (shape == 0 || l.high < -80) return shifted_power(location, scale, log_y, 1);
    return affine(location, scale, divide(expm1(shape > 0 ? exp(l) : negative(exp(l))), {shape, 0}));
  }
  const Number v = multiply(y, {shape, 0});
  if (std::abs(v.high) < 1e-40) return affine(location, scale, y);
  if (v.high > 690) return shape > 0
      ? shifted_power(location, 1, add(v, add(log(scale), negative(log(shape)))), 1)
      : -shifted_power(-location, 1, add(v, add(log(scale), negative(log(-shape)))), 1);
  return affine(location, scale, divide(expm1(v), {shape, 0}));
}
// location+scale*(exp(v)-1)^(1/power), for power of either sign.
inline double shifted_expm1_power(double location, double scale, Positive v, double power) {
  if (v.log.high > 600) {
    // The power can bring v back into range before the exponential.
    const Number exponent = quotient(v, std::abs(power)).value;
    return shifted_power(location, scale, power > 0 ? exponent : negative(exponent), 1);
  }
  return shifted_power(location, scale, log_expm1(v), power);
}
} // namespace two_word

// Standard normal smaller log tail. Mills' continued fraction remains in
// range after erfc underflows; 80 levels converge to double precision at 8.
inline double normal_log_upper(double z) {
  if (std::isnan(z)) return kNaN;
  if (z < 0.0) return log1mexp(normal_log_upper(-z));
  if (z < 8.0) return std::log(std::erfc(z / std::sqrt(2.0)) / 2.0);
  if (z == kPosInf) return kNegInf;
  double r = 0.0;
  for (int k = 80; k >= 1; --k) r = k / (z + r);
  return -(0.5*z)*z - 0.91893853320467274178 - std::log(z+r);
}
// Natural upper normal tail for 0<=z<37.5, with z/sqrt(2)'s rounding restored.
inline double normal_upper(double z) {
  constexpr double root = 0.7071067811865476, root_low = -4.833646656726457e-17;
  const double y = z * root, error = libm::fma(z, root, -y) + z * root_low;
  return 0.5 * std::erfc(y) - libm::exp(-y * y) * error * 0.56418958354775628695;
}
// exp(log(p)) - 1/2 near the median, with the residual of binary64 log(2).
// This preserves the nonzero quantile at log(p) = double(-log(2)).
inline double probability_offset(double p, bool log_p) {
  return log_p ? 0.5 * std::expm1((p + 0.69314718055994530942) +
                                 2.3190468138462996155e-17) : p - 0.5;
}
namespace two_word {
inline Number log_root_two_pi() { return {0.9189385332046728, -3.8782941580672414e-17}; }
inline Number root_two_pi() { return {2.5066282746310007, -1.8328579980459167e-16}; }
// exp(-z^2/2)/sqrt(2*pi).
inline Number normal_density(double z) {
  const double square = 0.5 * z * z;
  return divide(exp({-square, -libm::fma(0.5 * z, z, -square)}), root_two_pi());
}
// Phi(z)-1/2 over the density for 0<=z<=3, by its positive series.
inline Number normal_central_ratio(double z) {
  const Number square = multiply({z, 0}, {z, 0});
  Number term{z, 0}, total = term;
  for (int k = 3; k < 160 && term.high > 1e-26 * total.high; k += 2) {
    term = divide(multiply(term, square), {double(k), 0});
    total = add(total, term);
  }
  return total;
}
// log(1-Phi(z)) and the hazard density/(1-Phi) for z>=0.
struct NormalUpper { Number log; double hazard; };
inline NormalUpper normal_upper_tail(double z) {
  if (z < 3) {
    const Number density = normal_density(z);
    const Number q = add({0.5, 0}, negative(multiply(density, normal_central_ratio(z))));
    return {log(q), density.high / q.high};
  }
  // Mills' continued fraction; the omitted levels are below 1e-20 relative.
  double r = 0;
  for (int k = 10 + static_cast<int>(650 / (z * z)); k >= 2; --k) r = k / (z + r);
  const Number hazard = add({z, 0}, divide({1, 0}, sum(z, r)));
  const double square = (0.5 * z) * z;
  const Number exponent{-square, -libm::fma(0.5 * z, z, -square)};
  return {add(add(exponent, negative(log_root_two_pi())), negative(log(hazard))), hazard.high};
}
// z with Phi(z)-1/2 = d, 0<=d<=0.3, relatively accurate at zero.
inline Number normal_central_quantile(Number d) {
  const Number y = multiply(d, root_two_pi());
  const double s = y.high * y.high;
  double z = y.high * (1 + s * (1.0 / 6 + s * (7.0 / 120 + s * (127.0 / 5040 + s * 0.012))));
  if (s < 1e-32) return y;
  // Halley: the residual step u solves u*(1+z*u/2) = gap/density.
  Number step{0, 0};
  for (int i = 0; i < 2; ++i) {
    z += step.high;
    const Number density = normal_density(z);
    const Number gap = add(divide(d, density), negative(normal_central_ratio(z)));
    step = gap;
    step.high *= 1 + 0.5 * z * gap.high;
  }
  return add({z, 0}, step);
}
// z>=0 with log(1-Phi(z)) = t, for t<=-log(2).
inline Number normal_upper_quantile(Number t) {
  if (!(t.high < 0)) return {kNaN, 0};
  if (t.high == kNegInf) return {kPosInf, 0};
  const double s = std::sqrt(-t.high) * 1.4142135623730951;
  double z = s > 30 ? s - (0.9189385332046728 + std::log(s)) / s
      : s - (2.515517 + s * (0.802853 + s * 0.010328)) /
            (1 + s * (1.432788 + s * (0.189269 + s * 0.001308)));
  // Newton on the concave log tail; its error squares at each step.
  for (int i = 0; i < 6; ++i) {
    if (!(z >= 0)) z = 0;
    const NormalUpper v = normal_upper_tail(z);
    const Number gap = add(v.log, negative(t));
    const double step = gap.high / v.hazard;
    // The curvature of the log tail is hazard*(hazard-z), at most one.
    const double second = -0.5 * step * step * (v.hazard - z);
    if (std::abs(step) < 1e-6 * (1 + z)) return add({z, 0}, renormalize(step, second));
    z += step + second;
  }
  return {kNaN, 0};
}
inline Number normal_quantile(double p, bool lower, bool log_p) {
  // Twice the signed distance of the probability from one half.
  const Number mass = log_p ? expm1(add({p, 0}, log_two())) : sum(2 * p, -1);
  if (std::abs(mass.high) < 0.5) {
    const bool negative_side = (mass.high < 0) == lower;
    const double sign = mass.high < 0 ? -0.5 : 0.5;
    const Number z = normal_central_quantile({sign * mass.high, sign * mass.low});
    return negative_side ? negative(z) : z;
  }
  const bool small = mass.high < 0;
  const Number z = normal_upper_quantile(log_probability(p, !small, log_p));
  return small == lower ? negative(z) : z;
}
} // namespace two_word
inline double normal_quantile(double p, bool lower, bool log_p) {
  if (!(log_p ? p <= 0 : p >= 0 && p <= 1)) return kNaN;
  if (p == (log_p ? kNegInf : 0.0)) return lower ? kNegInf : kPosInf;
  if (p == (log_p ? 0.0 : 1.0)) return lower ? kPosInf : kNegInf;
  return two_word::normal_quantile(p, lower, log_p).high;
}
// Q(z)/phi(z) and 1-z*Q(z)/phi(z). The second quantity is also
// -M'(z), needed by normal convolutions and inverse-Gaussian tails.
inline double normal_log_mills(double z) {
  if (z < 8.0) return normal_log_upper(z)+(0.5*z)*z+0.91893853320467274178;
  double r=0.0;
  for (int k=80;k>=1;--k) r=k/(z+r);
  return -std::log(z+r);
}
inline double normal_log_mills_slope(double z) {
  if (z < 8.0) return std::log1p(-z*libm::exp(normal_log_mills(z)));
  double r=0.0;
  for (int k=80;k>=2;--k) r=k/(z+r);
  const double h=1.0/(z+r);
  return std::log(h)-std::log(z+h);
}

// Gamma helpers require special.hpp for these no-throw backend wrappers.
inline double gamma_p(double a, double x);
inline double gamma_q(double a, double x);
inline double lgamma1p(double x);
// Unit-scale gamma evaluated in log coordinates, shared by the gamma,
// inverse gamma, loggamma and transformed gamma families.
inline LogTails gamma_log_tails(double lx, double a, double supplied_x=kNaN) {
  if (!(a > 0.0 && std::isfinite(a)) || std::isnan(lx))
    return {kNaN, kNaN, false};
  if (lx == kNegInf) return tails_from_log(kNegInf, true);
  if (lx > std::log(std::numeric_limits<double>::max()))
    return tails_from_log(kNegInf, false);
  const double x = std::isnan(supplied_x)?libm::exp(lx):supplied_x;
  if(a>=16 && x>0 && std::isfinite(x)) {
    const double root=std::sqrt(a), w=root*log_positive_ratio(x,a);
    return tails_from_log(gamma_centered::log_tail(w,1/root),w<0);
  }
  if (lx < -36.0)
    return tails_from_log(a*lx - (a<=1.0/32?lgamma1p(a):libm::lgamma(a+1.0)), true);
  const double p = gamma_p(a,x), q = gamma_q(a,x);
  if (p > 1e-280 && p <= 0.5) return tails_from_log(std::log(p), true);
  if (q > 1e-280 && q < 0.5) return tails_from_log(std::log(q), false);
  if (x < a+1.0) {
    double sum = 1.0, term = 1.0;
    bool converged=false;
    for (int k=1; k<100000; ++k) {
      term *= x/(a+k); sum += term;
      if (term <= sum*2e-16) {converged=true;break;}
    }
    if(!converged) return {kNaN,kNaN,false};
    return tails_from_log(gamma_log_density_positive(x,a,1)+lx-std::log(a)+std::log(sum), true);
  }
  // Lentz fraction for Q(a,x); only used outside the backend's safe range.
  const double tiny = 1e-300;
  double b=x+1.0-a, c=1.0/tiny, d=1.0/b, h=d;
  bool converged=false;
  for (int k=1; k<100000; ++k) {
    const double an=-static_cast<double>(k)*(k-a);
    b += 2.0; d=an*d+b; if (std::abs(d)<tiny) d=tiny;
    c=b+an/c; if (std::abs(c)<tiny) c=tiny;
    d=1.0/d; const double delta=d*c; h*=delta;
    if (std::abs(delta-1.0)<4e-16) {converged=true;break;}
  }
  if(!converged || !(h>0)) return {kNaN,kNaN,false};
  return tails_from_log(gamma_log_density_positive(x,a,1)+lx+std::log(h), false);
}
inline LogTails gamma_centered_physical_tails(double x,double a,double scale) {
  int es=0,ea=0;
  const double ms=std::frexp(scale,&es),ma=std::frexp(a,&ea);
  const double mean=ms*ma, low=libm::fma(ms,ma,-mean);
  const double normalized=std::scalbn(x,-(es+ea));
  double lr;
  if(normalized>=mean*0.5 && normalized<=mean*2)
    lr=std::log1p(((normalized-mean)-low)/mean);
  else if(normalized>=std::numeric_limits<double>::min() && std::isfinite(normalized))
    lr=std::log(normalized)-std::log(mean);
  else lr=std::log(x)-std::log(scale)-std::log(a);
  const double root=std::sqrt(a), w=root*lr;
  return tails_from_log(gamma_centered::log_tail(w,1/root),w<0);
}
inline bool gamma_laplace_tails(double x,double a,double scale,LogTails &answer) {
  if(a<1 || !(x>0) || !std::isfinite(x)) return false;
  int es=0,ea=0;
  const double ms=std::frexp(scale,&es), ma=std::frexp(a,&ea);
  const double mean=ms*ma, low=libm::fma(ms,ma,-mean);
  const double normalized=std::scalbn(x,-(es+ea));
  if(!std::isfinite(normalized)) return false;
  const double one_scale=std::scalbn(ms,-ea);
  const double difference=((normalized-mean)-low)+one_scale;
  if(difference==0) return false;
  const double log_units=std::log(std::abs(difference))-std::log(one_scale);
  // Upper remainder <= H/h^2. For the lower tail, restricting to [x/2,x]
  // gives <=4H/h^2 plus exp(-h*x/2); this test bounds both by 1e-12.
  if(std::log(4.0)+std::log(a-1)-2*log_units>=std::log(5e-13)) return false;
  const double log_slope=std::log(std::abs(difference))+(es+ea)*0.69314718055994530942
      -std::log(x)-std::log(scale);
  const double lp=gamma_log_density_positive(x,a,scale)-log_slope;
  answer=tails_from_log(lp,difference<0);
  return true;
}

} // namespace special
} // namespace cppunivariate
