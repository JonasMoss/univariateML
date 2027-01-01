// Monotone normal-quantile transforms. The two families have the same
// location, scale, skew and tail interface but different Jacobians.
#pragma once
#include "../../core/libm.hpp"
#include "../norm/dpqr.hpp"
#include <algorithm>
#include <cmath>
#include <limits>

namespace cppunivariate { namespace g_transform {

typedef ExtendedReal Real;
constexpr Real c=CPPUNIV_EXTENDED_LITERAL(0.8,0.8L);
constexpr Real half_log_tau=CPPUNIV_EXTENDED_LITERAL(.91893853320467274,.918938533204672741780329736L);

inline bool valid(double mu,double sigma,double g,double tail) {
  return std::isfinite(mu) && sigma>0 && std::isfinite(sigma) &&
         std::isfinite(g) && tail>=0 && std::isfinite(tail);
}

struct Jacobian {
  Real log_ratio;  // log(T(z)/z)
  Real elasticity; // z T'(z)/T(z), positive including at z=0 by continuity
};

template<bool H>
inline Jacobian transform(Real r,Real g,Real tail) {
  const Real u=g*r;
  if constexpr (!H) {
    const Real a=std::abs(u)>50 ? std::copysign(Real(1),u) : std::tanh(u/2);
    const Real skew=std::abs(u)>50 ? 0 : c*(u/2)*(1-a)*(1+a)/(1+c*a);
    const Real rr=r*r;
    const Real lr=std::isinf(rr) ? 2*std::log(r) : std::log1p(rr);
    const Real frac=rr>1 ? 1-1/(1+rr) : rr/(1+rr);
    return {tail*lr+std::log1p(c*a),1+skew+2*(tail*frac)};
  } else {
    const Real hrr=(tail*r)*r;
    if (u==0) return {hrr/2,1+hrr};
    if (u>40) return {u-std::log(u)+hrr/2,u+hrr};
    if (u < -40) return {-std::log(-g)-std::log(r)+hrr/2,
        u < -750 ? hrr : hrr-u*std::exp(u)};
    return {std::log(std::expm1(u)/u)+hrr/2,u/(-std::expm1(-u))+hrr};
  }
}

// For negative g*z the h=0 limit has a finite endpoint. Retain the
// small residual of sigma+g*(x-mu), even within a few ulps of that edge.
inline Real edge_residual(Real x,Real mu,Real sigma,Real g) {
  const Real y=x-mu;
  if (!std::isfinite(y)) {
    if (!std::isfinite(x) || !std::isfinite(mu)) return NAN;
    return 2*edge_residual(x/2,mu/2,sigma/2,g);
  }
  const Real low=std::abs(x)>=std::abs(mu) ? (x-y)-mu : x-(y+mu);
  return libm::fma(g,y,sigma)+g*low;
}

inline Real endpoint(Real mu,Real sigma,Real g) {
  const Real numerator=libm::fma(mu,g,-sigma);
  return std::isfinite(numerator) ? numerator/g : mu-sigma/g;
}

struct Root {Real z,log_jac;};

template<bool H>
inline Root inverse(Real x,Real mu,Real sigma,Real g,Real tail) {
  if (x==mu) return {0,0};
  const Real delta=x-mu;
  const Real y=std::abs(delta)/sigma;
  const Real a=x<mu ? -g : g;
  const Real target=y>0 && std::isfinite(y) ? std::log(y) :
      (std::isfinite(delta) ? std::log(std::abs(delta)) :
       std::log(std::abs(x/2-mu/2))+std::log(Real(2)))-std::log(sigma);
  if (y==0) return {0,0};
  if (g==0 && tail==0) return {delta/sigma,0};
  // Solve in log radius. Beyond these bounds even a standard normal
  // log tail rounds to infinity, or the transform rounds to zero.
  Real lo=-750,hi=360,w=target,edge=0;
  if constexpr (H) {
    if (a<0 && -a*y>.5) {
      const Real e=edge_residual(x,mu,sigma,g);
      edge=std::abs(e)<sigma/2 ? std::log1p(-e/sigma) : target+std::log(-a);
      if (tail==0) {
        if (e<=0) return {std::copysign(Real(INFINITY),delta),0};
        const Real u=std::log(e)-std::log(sigma);
        return {u/g,u};
      }
    }
    if (tail==0) {
      const Real u=std::isfinite(a*y) ? std::log1p(a*y) : target+std::log(a);
      return {u==0 ? delta/sigma : u/g,u};
    }
    const Real lh=std::log(tail);
    if (target+lh/2>0)
      w=(std::log(1+2*target+lh)-lh)/2;
    if (a>0 && a*y>1) {
      const Real u=std::isfinite(a*y) ? std::log1p(a*y) : target+std::log(a);
      w=std::min(w,std::log(u)-std::log(a));
    }
    if (a<0 && -a*y>.5) {
      // At the h=0 endpoint, |g*z| is of order log(g^2/h)
      // for small positive h. Starting at the limiting lognormal
      // solution may otherwise take one Newton step per log unit.
      const Real balance=2*std::log(-a)-lh+std::log(Real(2));
      if (balance>8) {
        Real u=balance;
        for (int i=0;i<3;++i) u=balance-2*std::log(u);
        w=std::log(u)-std::log(-a);
      }
      if (edge<0) w=std::min(w,std::log(-std::log(-std::expm1(edge)))-std::log(-a));
      if (edge>0) w=std::max(w,(std::log(2*edge)-lh)/2);
    }
  } else if (tail>0) {
    if (target>0) w=target/(1+2*tail);
    if (tail>1 && target+std::log(tail)/2>0)
      w=std::min(w,(std::log(1+target+std::log(tail)/2)-std::log(tail))/2);
  }
  w=std::clamp(w,lo,hi);
  for (int step=0;step<128;++step) {
    const Real r=std::exp(w);
    const auto t=transform<H>(r,a,tail);
    Real residual=(w-target)+t.log_ratio;
    if constexpr (H) {
      // This form remains relative to the distance from the asymptote
      // when the leading log-radius and log-exprel terms cancel.
      if (a*r < -1 && -a*y>.5)
        residual=std::log1p(-std::exp(a*r))+(tail*r)*r/2-edge;
    }
    if (residual>0) hi=w;
    else if (residual<0) lo=w;
    else if (residual==0) return {std::copysign(r,delta),t.log_ratio+std::log(t.elasticity)};
    else break;
    const Real correction=residual/t.elasticity;
    const Real trial=w-correction;
    if (trial==w || hi-lo<=4*std::numeric_limits<Real>::epsilon()*(1+std::abs(w))) {
      if (w>=360 && residual<0) return {std::copysign(Real(INFINITY),delta),0};
      return {std::copysign(r,delta),t.log_ratio+std::log(t.elasticity)};
    }
    w=(trial>lo && trial<hi && std::abs(correction)>.001*(hi-lo)) ||
        (trial>lo && trial<hi && std::abs(correction)<1)
        ? trial : (lo+hi)/2;
  }
  return {NAN,NAN};
}

template<bool H>
inline double density(double x,double mu,double sigma,double g,double tail,bool log) {
  if (!valid(mu,sigma,g,tail) || std::isnan(x)) return special::kNaN;
  if (g==0 && tail==0) return distributions::dnorm(x,mu,sigma,log);
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  const auto t=inverse<H>(x,mu,sigma,g,tail);
  const Real ld=-(t.z/2)*t.z-half_log_tau-std::log(Real(sigma))-t.log_jac;
  return log ? ld : std::exp(ld);
}

template<bool H>
inline double probability(double x,double mu,double sigma,double g,double tail,bool lower,bool log_p) {
  if (!valid(mu,sigma,g,tail) || std::isnan(x)) return special::kNaN;
  if ((g==0 && tail==0) || !std::isfinite(x))
    return distributions::pnorm(x,mu,sigma,lower,log_p);
  return distributions::pnorm(inverse<H>(x,mu,sigma,g,tail).z,0,1,lower,log_p);
}

template<bool H>
inline double forward(Real z,Real mu,Real sigma,Real g,Real tail) {
  if (z==0) return mu;
  const Real a=z<0 ? -g : g,r=std::abs(z);
  if constexpr (H) {
    // Expand around the lognormal endpoint to retain an exponentially
    // small quantile and its first change as the tail leaves zero.
    const Real u=a*r,b=(tail*r)*r/2;
    if (u < -1 && b<.5) {
      const Real e=endpoint(mu,sigma,g),d=sigma/g;
      if (std::isfinite(e) && std::isfinite(d))
        return libm::fma(d,std::exp(u+b)-std::expm1(b),e);
    }
    if (tail==0 && a!=0 && a*r<40) {
      return libm::fma(sigma,z*(u==0 ? Real(1) : std::expm1(u)/u),mu);
    }
  }
  const Real shift=transform<H>(r,a,tail).log_ratio;
  if (std::abs(shift)<300 && std::abs(z)<1e150)
    return libm::fma(sigma,z*std::exp(shift),mu);
  const Real length=std::exp(std::log(sigma)+std::log(r)+shift);
  return mu+std::copysign(length,z);
}

template<bool H>
inline double quantile(double p,double mu,double sigma,double g,double tail,bool lower,bool log_p) {
  if (!valid(mu,sigma,g,tail)) return special::kNaN;
  if (g==0 && tail==0) return distributions::qnorm(p,mu,sigma,lower,log_p);
  const auto tails=special::quantile_log_tails(p,lower,log_p);
  if (!tails.valid) return special::kNaN;
  if (std::isinf(tails.lower) || std::isinf(tails.upper)) {
    const double end=std::isinf(tails.lower) ? special::kNegInf : special::kPosInf;
    if constexpr (H) {
      if (tail==0 && g!=0 && g*end<0)
        return endpoint(mu,sigma,g);
    }
    return end;
  }
  const auto z=special::two_word::normal_quantile(p,lower,log_p);
  return forward<H>(Real(z.high)+z.low,mu,sigma,g,tail);
}

} } // namespace cppunivariate::g_transform
