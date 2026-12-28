// Integrate the GIG law of log X about its mode. The same kernel
// supplies the normalizer, probability tails and likelihood moments.
#pragma once
#include "../../special/special.hpp"
#include "../../special/three_word.hpp"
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
    if (std::isinf(value)) {
      const Real v=std::exp(log_value/2)*t;
      return v*v*q;
    }
    return (value*t)*t*q;
  }
  Real change(Real t) const {
    if (t>40) return shifted(t);
    const Real delta=std::expm1(t);
    if (std::isfinite(value)) return value*delta;
    return std::copysign(std::exp(log_value+std::log(std::abs(delta))),delta);
  }
};

// Outward log-density drop from a point on either side of the mode.
// b is the initial slope of the drop. Both remaining terms are positive.
struct Side {
  Factor p, q;
  Real b;
  Real drop(Real t) const { return b*t+p.loss(t)+q.loss(-t); }
  Side beyond(Real t) const {
    const Real slope = p.change(t)-q.change(-t);
    return {Factor(p.log_value+t),Factor(q.log_value-t),slope};
  }

  // An upper bracket for a unit drop suffices for both integration
  // and sampling. Convexity implies drop(u*w) >= u when u >= 1.
  Real width() const {
    const Real root = std::exp(std::max(p.log_value,q.log_value)/2);
    Real w = std::min(Real(1),1/std::max(b,root));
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
    const Real small = l==0 ? big : (a-big)+b;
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

// Close to the mode, subtracting two rounded logarithms can move a
// concentrated law by many standard deviations. With P=psi*x^2,
// Q=chi, L=2*lambda*x the half-angle identity gives
// tanh((log(x)-mode)/2)=(P-Q-L)/(P+Q+hypot(L,2*sqrt(P*Q))).
// Remove a common power of two and preserve the product residuals.
inline Real displacement(Real difference, double x, double lambda, double chi, double psi) {
  if (std::abs(difference)>.25) return difference;
  namespace tw=special::three_word;
  int ex, ep, eq, el;
  const double u=std::frexp(x,&ex), a=std::frexp(psi,&ep);
  const double c=std::frexp(chi,&eq), l=std::frexp(lambda,&el);
  ep+=2*ex;
  el+=ex+1;
  const int common=std::max({ep,eq,lambda==0 ? eq : el});
  const auto p=tw::multiply(tw::multiply({std::ldexp(a,ep-common)},{u}),{u});
  const double q=std::ldexp(c,eq-common);
  const auto linear=tw::multiply({std::ldexp(l,el-common)},{u});
  const auto delta=tw::add_scalar(tw::add(p,tw::negative(linear)),-q);
  const Real h=std::hypot(linear.high,2*std::sqrt(p.high)*std::sqrt(q));
  return 2*std::atanh(delta.high/(p.high+q+h));
}

// Round in the original units when the distribution is narrower
// than the spacing between floating-point log observations.
inline Real from_offset(const Kernel& k, Real t, double lambda, double chi, double psi) {
  if (std::abs(t)<1e-5) {
    const double x=std::exp(k.mode);
    if (std::isnormal(x)) {
      const Real delta=displacement(0,x,lambda,chi,psi);
      return x+x*std::expm1(t-delta);
    }
  }
  return std::exp(k.mode+t);
}

// Sample log W relative to its mode without materializing squared
// parameters. GH also uses this sampler for its latent variance.
template<typename Rng>
inline Real sample_offset(Rng& rng,const Kernel& k) {
  const auto l = k.side(true).width(), r = k.side(false).width();
  for (int i=0; i<1000; ++i) {
    const bool left = rng.runif(0.,1.) < l/(l+r);
    const bool tail = rng.runif(0.,1.) < 1/(1+std::exp(1.));
    const double u = rng.runif(0.,1.);
    const double v = tail ? 1-std::log1p(-u) : u;
    const auto d = v*(left ? l : r);
    if (std::log(rng.runif(0.,1.)) <= (tail ? v : 0)-k.side(left).drop(d))
      return left ? -d : d;
  }
  return special::kNaN;
}

inline bool valid(double lambda, double chi, double psi) {
  return std::isfinite(lambda) && std::isfinite(chi) && chi>0 && std::isfinite(psi) && psi>0;
}

inline Kernel kernel(double lambda, double chi, double psi) {
  return Kernel(lambda,std::log(Real(chi))-log2_value,std::log(Real(psi))-log2_value);
}

} } // namespace cppunivariate::gig_detail
