// Pearson IV in the PearsonDS coordinates.  The height at the mode and
// the log density relative to it avoid cancellation on the two limit faces.
#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include <array>
#include <cmath>
#include <complex>
#include <limits>

namespace cppunivariate { namespace pearson4_detail {
typedef ExtendedReal Real;
typedef std::complex<Real> Complex;
constexpr Real pi4 = CPPUNIV_EXTENDED_LITERAL(3.141592653589793,3.1415926535897932384626433832795L);
constexpr Real log2p = CPPUNIV_EXTENDED_LITERAL(.6931471805599453,.693147180559945309417232121458L);

inline bool valid(double location,double scale,double m,double nu) {
  return std::isfinite(location) && scale>0 && std::isfinite(scale) &&
         m>.5 && std::isfinite(m) && std::isfinite(nu);
}

// B_{2j}/(2j(2j-1)). Shift to Re z >= 16. The first omitted term
// times sec(arg(z)/2)^18 is < 7e-19 for |z| >= 16, Re z >= 16.
constexpr std::array<Real,8> bern{{Real(1)/12,-Real(1)/360,Real(1)/1260,
    -Real(1)/1680,Real(1)/1188,-Real(691)/360360,Real(1)/156,-Real(3617)/122400}};
inline Real stirling(Complex z) {
  const Complex iz=Real(1)/z, w=iz*iz;
  Complex s=0;
  for (int j=7;j>=0;--j) s=bern[j]+s*w;
  return (iz*s).real();
}

inline Real log_radius(Real x) {
  return std::abs(x)<1 ? std::log1p(x*x)/2 : std::log(std::hypot(Real(1),x));
}

// Analytic derivatives of log Gamma, with no phase choices or differencing.
struct Psi { Complex first,second; };
inline Psi psi(Complex z) {
  Complex p=0,q=0;
  while (z.real()<16) {
    const Complex r=Real(1)/z;
    p-=r;
    q+=r*r;
    z+=1;
  }
  const Complex r=Real(1)/z;
  p+=std::log(z)-r/Real(2);
  q+=r+r*r/Real(2);
  Complex t=r*r;
  for (int j=0;j<8;++j) {
    const Complex b=Real(2*j+1)*bern[j]*t;
    p-=b;
    q+=Real(2*j+2)*r*b;
    t*=r*r;
  }
  return {p,q};
}

// log C - m log(1+r^2) + nu atan(r), r = nu/(2m).
// Shift the complex and real Gamma terms together. The large skew
// contribution reduces to an angle between two vectors.
inline Real logpeak(Real m,Real nu) {
  const Real v=nu/2, r=v/m;
  Real h;
  if (m<16) {
    h=libm::lgamma(m)-libm::lgamma(m-Real(.5))-std::log(pi4)/2;
  } else {
    h=std::log(m/pi4)/2-(m-1)*std::log1p(-Real(.5)/m)-Real(.5)
        +stirling(m)-stirling(m-Real(.5));
  }
  Real u=m;
  for (;u<16;++u) h-=2*log_radius(v/u);
  h+=2*(stirling(Complex(u,v))-stirling(u));
  if (m==u) return h-log_radius(r);
  const Real shift=std::abs(v)>u
      ? std::atan2((u-m)/v,1+(m/v)*(u/v))
      : std::atan2((u-m)*v,u*m+v*v);
  return h+(2*u-1)*log_radius(v/u)-2*m*log_radius(r)+nu*shift;
}

struct Kernel {
  Real m,nu,a,r,peak,mode;
  Kernel(Real shape,Real skew)
    :m(shape),nu(skew),a(2*(shape-Real(.5))),r((skew/2)/shape),
     peak(logpeak(shape,skew)),mode(std::asinh(-skew/a)) {}

  // The linear term in the Taylor expansion at z=-r is pure imaginary.
  // Divide the remaining series by the first factor before evaluating.
  Real logratio(Real z) const {
    const Real d=z+r, h=std::hypot(Real(1),r);
    if (std::abs(d)<h/8) {
      const Complex w=Complex(0,d)/Complex(1,-r);
      Complex sum=0;
      for (int j=22;j>=2;--j) sum=(Real(1)/j-sum)*w;
      return -2*(m*d)*sum.imag();
    }
    const Real angle=std::atan2(d,1-r*z);
    return 2*m*(log_radius(r)-log_radius(z))-nu*angle;
  }

  // In t=asinh(z), the log density has derivative
  // -(a*sinh(t)+nu)/cosh(t), with a single maximum at mode.
  Real transformed(Real t) const {
    if (std::abs(t)<20) {
      const Real z=std::sinh(t);
      return peak+logratio(z)+log_radius(z);
    }
    const Real e=std::exp(-std::abs(t));
    const Real logh=std::abs(t)-log2p+std::log1p(e*e);
    const Real side=t>0 ? 1 : -1;
    const Real angle=side*(std::atan2(Real(1),-side*r)-2*std::atan(e));
    if (std::abs(t)<std::log(std::numeric_limits<Real>::max())-1 &&
        std::abs(std::sinh(t)+r)<std::abs(r)/8)
      return peak+logratio(std::sinh(t))+logh;
    return peak+log_radius(r)+a*(log_radius(r)-logh)-nu*angle;
  }
};

} } // namespace cppunivariate::pearson4_detail
