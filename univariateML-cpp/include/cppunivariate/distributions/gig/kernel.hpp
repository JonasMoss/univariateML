// Integrate the GIG law of log X about its mode. The same kernel
// supplies the normalizer, probability tails and likelihood moments.
#pragma once
#include "../../special/special.hpp"
#include <array>
#include <cmath>
#include <algorithm>

namespace cppunivariate { namespace gig_detail {

typedef ExtendedReal Real;
constexpr Real log2_value = CPPUNIV_EXTENDED_LITERAL(.6931471805599453,.693147180559945309417232121458L);

// A positive exponential coefficient can underflow even though its
// product with exp(t) is ordinary. Keep its logarithm as well.
struct Factor {
  Real log_value, value;
  explicit Factor(Real l) : log_value(l), value(std::exp(l)) {}
  Real shifted(Real t) const {
    if (std::abs(t) < 350 && std::isnormal(value)) return value*std::exp(t);
    return std::exp(log_value+t);
  }
  Real loss(Real t) const {
    if (t > 40) return shifted(t);
    if (std::abs(t) > .01) return value*(std::expm1(t)-t);
    const Real q = Real(1)/2+t*(Real(1)/6+t*(Real(1)/24+t*(Real(1)/120+
                  t*(Real(1)/720+t*(Real(1)/5040+t/40320)))));
    return (value*t)*t*q;
  }
};

// Outward log-density drop from a point on either side of the mode.
// b is the initial slope of the drop. Both remaining terms are positive.
struct Side {
  Factor p, q;
  Real b;
  Real drop(Real t) const { return b*t+p.loss(t)+q.loss(-t); }
  Side beyond(Real t) const {
    const Real slope = (t > 40 ? p.shifted(t) : p.value*std::expm1(t))-q.value*std::expm1(-t);
    return {Factor(p.log_value+t),Factor(q.log_value-t),slope};
  }

  // An upper bracket for a unit drop suffices for both integration
  // and sampling. Convexity implies drop(u*w) >= u when u >= 1.
  Real width() const {
    const Real h = std::max(p.value,q.value);
    Real w = std::min(Real(1),1/std::max(b,std::sqrt(h)));
    while (w < 4096 && drop(w) < 1) w *= 2;
    return w;
  }

  template<class Visitor>
  void visit(Visitor& add, int order = 0) const {
    // Sixteen-point Gauss-Legendre on doubling intervals. Limit panel
    // width in log units so a very broad central plateau cannot hide
    // a narrow exponential tail.
    constexpr std::array<double,8> nodes{{.09501250983763744,.2816035507792589,
        .4580167776572274,.6178762444026438,.755404408355003,.8656312023878317,
        .9445750230732326,.9894009349916499}};
    constexpr std::array<double,8> weights{{.1894506104550685,.1826034150449236,
        .16915651939500254,.14959598881657673,.12462897125553387,.09515851168249278,
        .06225352393864789,.027152459411754095}};
    const Real step = width();
    Real left = 0, len = std::min(step,Real(1));
    for (int i=0; i<4096 && len>0; ++i) {
      const Real half = len/2, mid = left+half;
      for (int j=0; j<8; ++j) {
        const Real dx = half*nodes[j];
        for (Real t : {mid-dx,mid+dx})
          add(t,half*weights[j]*std::exp(-drop(t)));
      }
      left += len;
      if (drop(left) >= 54+order*left) break;
      len = std::min(Real(1),2*len);
    }
  }
  Real mass() const {
    Real total = 0, error = 0;
    auto sum = [&](Real, Real weight) {
      const Real w = weight-error, next = total+w;
      error = (next-total)-w;
      total = next;
    };
    visit(sum);
    return total;
  }
};

struct Kernel {
  Real mode, log_p, log_q;
  // a and b are logs of the inverse and direct rates chi/2, psi/2.
  Kernel(Real lambda, Real a, Real b) {
    const Real l = std::abs(lambda), z = std::exp((a+b)/2+log2_value);
    const Real scale = std::max(l,z);
    const Real big = scale > 0 ? std::log(scale)+std::log((l/scale+
        std::hypot(l/scale,z/scale))/2) : (a+b)/2;
    const Real small = (a-big)+b;
    log_p = lambda >= 0 ? big : small;
    log_q = lambda >= 0 ? small : big;
    mode = l <= z && z > 0 ? (a-b)/2+std::asinh(lambda/z)
                           : lambda > 0 ? big-b : a-big;
  }
  Side side(bool left) const {
    return {Factor(left ? log_q : log_p),Factor(left ? log_p : log_q),0};
  }
  Real normalizer() const { return side(true).mass()+side(false).mass(); }
  Real loss(Real t) const { return side(t<0).drop(std::abs(t)); }
};

inline bool valid(double lambda, double chi, double psi) {
  return std::isfinite(lambda) && std::isfinite(chi) && chi>0 && std::isfinite(psi) && psi>0;
}

inline Kernel kernel(double lambda, double chi, double psi) {
  return Kernel(lambda,std::log(Real(chi))-log2_value,std::log(Real(psi))-log2_value);
}

} } // namespace cppunivariate::gig_detail
