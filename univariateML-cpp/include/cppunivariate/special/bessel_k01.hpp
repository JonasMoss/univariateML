// K0 and K1 with the exponential scale removed.
#pragma once
#include "special.hpp"

namespace cppunivariate { namespace special {

inline double bessel_k01_asymptotic(int order, double reciprocal) {
  const double mu = 4.0 * order * order;
  double term = 1, correction = 0;
  for (int k=1; k<=32; ++k) {
    const double odd = 2*k-1;
    term *= ((mu-odd*odd)/(8*k))*reciprocal;
    correction += term;
    if (std::abs(term) < 0x1p-57) break;
  }
  return correction;
}

// z*K1(z)*exp(z), regular at z=0. Also used in the Cauchy density chart.
inline double bessel_k1_small_factor(double z) {
  constexpr double gamma_minus_log_two = -0.11593151565841244881;
  return 1 + (0.5*z)*z*(std::log(z)+gamma_minus_log_two-0.5);
}

inline double bessel_k01_scaled(int order, double z) {
  if (!(z>0) || (order!=0 && order!=1)) return kNaN;
  if (z==kPosInf) return 0;
  if (z<1e-5) {
    if (order==1) {
      if (z<=0x1p-1024) return kPosInf; // use the logarithmic member here
      return std::exp(z)*(bessel_k1_small_factor(z)/z);
    }
    const double leading = -std::log(z)+0.11593151565841244881;
    return std::exp(z)*(leading+(0.25*z)*z*(leading+1));
  }
  if (z<32) {
    const ExtendedReal x=z;
    return static_cast<double>(std::exp(x)*bessel_k01_unscaled(order,x));
  }
  return (1.2533141373155002512/std::sqrt(z))*
      (1+bessel_k01_asymptotic(order,1/z));
}

inline double bessel_k01_log_scaled(int order, double z) {
  if (!(z>0) || (order!=0 && order!=1)) return kNaN;
  if (order==1 && z<1e-5)
    return -std::log(z)+z+std::log(bessel_k1_small_factor(z));
  return std::log(bessel_k01_scaled(order,z));
}

// log(exp(z)*z*K1(z)) when z itself can exceed the floating-point range.
inline double bessel_k1_log_factor(double logz) {
  if (logz < -37) return std::exp(logz);
  if (logz < -11.512925464970229) {
    const double z=std::exp(logz);
    return z+std::log(bessel_k1_small_factor(z));
  }
  if (logz >= 3.4657359027997265)
    return 0.22579135264472743236+0.5*logz+
        std::log1p(bessel_k01_asymptotic(1,std::exp(-logz)));
  const double z=std::exp(logz);
  return std::log(z*bessel_k01_scaled(1,z));
}

} }
