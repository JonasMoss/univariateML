// Sums of (k+v)^(-s) exp(-omega*k) on integer intervals. Also used by
// finite Zipf--Mandelbrot. No allocation proportional to support.
#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
#include <map>

namespace cppunivariate {
namespace power_lattice {

enum class Need { Mass, Cutoff, Shift };
typedef CPPUNIV_EXTENDED_REAL Real;

struct Law {
  Real s, omega, v;
  Real relative(Real k, Real r) const {
    if (k == r) return 0;
    const Real t = r+v, x = (k-r)/t;
    if (s<0 && omega>0 && std::abs(x)<.125) {
      // log(1+x)-x, with cancellation removed near a concentrated mode.
      Real f = -Real(1)/24;
      for (int i=23; i>=2; --i) f = (i%2 ? Real(1) : Real(-1))/i + x*f;
      return libm::fma(-s*x,x*f,libm::fma(-omega,t,-s)*x);
    }
    const Real lr = x<-.5 ? std::log(k+v)-std::log(t) : std::log1p(x);
    return libm::fma(-s,lr,-omega*(k-r));
  }
  Real peak(Real l, Real h) const {
    if (s>=0) return l;
    if (omega==0) return h;
    const Real k = std::floor(-s/omega-v);
    if (k<l) return l;
    if (k>=h) return h;
    return relative(k+1,k)>0 ? k+1 : k;
  }
};

struct Moments {
  // Log normalizer relative to the mode, then raw moments through order
  // two of log((k+v)/(base+v)) and either k/base-1 or (k-1)/(k+v).
  Real logZ=0, logx=0, y=0, log2=0, cross=0, y2=0;
  void add(Real w, Real l, Real a, Real ll, Real la, Real aa) {
    logZ+=w; logx+=l; y+=a; log2+=ll; cross+=la; y2+=aa;
  }
};

constexpr int degree = 40;
// u=(k-centre)/(n/2). Match terms of E[exp(t*u)]=sinh(t)/(n*sinh(t/n)).
inline std::array<Real, degree/2+1> lattice_moments(Real n) {
  std::array<Real, degree/2+1> m{};
  m[0]=1;
  const Real inv=1/n;
  for (int i=2; i<=degree; i+=2) {
    Real a=Real(1)/(i+1), coef=1;
    for (int j=2; j<=i; j+=2) {
      coef *= (i-j+2)*inv/(j+1) * ((i-j+1)*inv/j);
      a -= coef*m[(i-j)/2];
      if (coef<1e-26) break;
    }
    m[i/2]=a;
  }
  return m;
}

template<Need need>
inline void block(Moments& z, Law law, Real anchor, Real base, Real c, Real n) {
  const Real weight=n*std::exp(law.relative(c,anchor));
  if (weight==0) return;
  const Real t=c+law.v, half=n/2, h=half/t;
  const Real a=libm::fma(-law.omega,t,-law.s)*h, b=-law.omega*half*h;
  const Real y0=need==Need::Shift ? (c-1)/t : (c-base)/base;
  const Real l0=std::abs(c-base)<(base+law.v)/2 ?
    std::log1p((c-base)/(base+law.v)) : std::log(t)-std::log(base+law.v);
  if (n==1) {
    if constexpr (need==Need::Mass) z.logZ+=weight;
    else z.add(weight,weight*l0,weight*y0,weight*l0*l0,weight*l0*y0,weight*y0*y0);
    return;
  }

  // f(u) is the weight relative to its value at c.
  // (1+h*u) f' = (a+b*u) f. Differentiate twice in -s for log
  // moments and multiply by y or y^2 for the remaining three sums.
  const auto m=lattice_moments(n);
  Real f=1, prev=0, l=l0, lp=0, ll=l0*l0, llp=0;
  Real y=y0, yy=y*y, ly=l*y;
  Moments chunk;
  for (int j=0; j<=degree; ++j) {
    if (j%2==0) {
      const Real r=m[j/2];
      if constexpr (need==Need::Mass) chunk.logZ+=r*f;
      else chunk.add(r*f,r*l,r*y,r*ll,r*ly,r*yy);
    }
    const Real g=a-j*h;
    const Real f1=(g*f+b*prev)/(j+1);
    if constexpr (need!=Need::Mass) {
      const Real l1=(g*l+b*lp+h*f)/(j+1);
      const Real ll1=(g*ll+b*llp+2*h*l)/(j+1);
      if constexpr (need==Need::Cutoff) {
        const Real y1=y0*f1+(half/base)*f;
        yy=y0*y1+(half/base)*y;
        ly=y0*l1+(half/base)*l;
        y=y1;
      } else {
        const Real y1=y0*f1+h*(f-y);
        yy=y0*y1+h*(y-yy);
        ly=y0*l1+h*(l-ly);
        y=y1;
      }
      llp=ll; ll=ll1; lp=l; l=l1;
    }
    prev=f; f=f1;
  }
  z.add(weight*chunk.logZ,weight*chunk.logx,weight*chunk.y,
        weight*chunk.log2,weight*chunk.cross,weight*chunk.y2);
}

template<Need need=Need::Mass>
inline Moments sum(Law law, Real lo, Real hi, Real base=1) {
  const Real anchor=law.peak(lo,hi);
  if (!std::isfinite(anchor)) return {NAN};
  Moments z;
  for (int dir : {-1,1}) {
    const Real end=dir<0 ? lo : hi;
    if (anchor==end) continue;
    Real k=anchor+dir;
    // Use blocks on which h<=1/8, |a|<2, |b|<1. Short intervals and
    // sharp peaks are summed directly, starting at the mode.
    for (int i=0;; ++i) {
      if (i>=50000 || !std::isfinite(k)) return {NAN};
      const Real remaining=dir*(end-k)+1;
      if (remaining<1) break;
      const Real t=k+law.v;
      const Real slope=libm::fma(law.omega,t,law.s)/t;
      if (i>0 && (i%8==0 || t>300)) {
        // The outward ratio is bounded by exp(-decay). For cutoff
        // moments absorb a quadratic growth envelope as well.
        Real decay=law.s<0 ? dir*slope : law.omega;
        Real guard=0;
        if constexpr (need==Need::Cutoff) {
          decay-=dir>0 ? 2/k : 0;
          guard=2*std::log1p(k/base)+2*std::log1p(std::log(base));
        } else if constexpr (need==Need::Shift) {
          guard=2*std::log1p(std::log1p((hi-1)/(1+law.v)));
        }
        const Real width=decay>0 ? std::min(std::log(remaining),-std::log(-std::expm1(-decay))) :
                                           std::log(remaining);
        if (law.relative(k,anchor)+guard+width < -51) break;
      }
      Real n=std::min(remaining,t*.21);
      if (slope!=0) n=std::min(n,Real(2)/std::abs(slope));
      if (law.omega>0) n=std::min(n,Real(1.45)*std::sqrt(t/law.omega));
      n=n>=64 ? std::floor(n) : Real(1);
      const Real next=k+dir*n;
      if (next==k) {
        // Far above the lattice resolution a short geometric tail is
        // more accurate than incrementing an unrepresentable index.
        if constexpr (need==Need::Mass) {
          if (i==0 && dir*slope>0 && std::abs(law.s)/(t*t) < 1e-17*slope*slope) {
            z.logZ+=std::exp(-dir*slope)/(-std::expm1(-dir*slope));
            break;
          }
        }
        return {NAN};
      }
      block<need>(z,law,anchor,base,k+dir*((n-1)/2),n);
      if (n>=remaining) break;
      k=next;
    }
  }
  // Preserve a log mass near zero even when one atom dominates.
  const Real logz=std::log1p(z.logZ);
  if constexpr (need!=Need::Mass) {
    block<need>(z,law,anchor,base,anchor,1);
    z.logx/=z.logZ; z.y/=z.logZ; z.log2/=z.logZ; z.cross/=z.logZ; z.y2/=z.logZ;
  }
  z.logZ=logz;
  return z;
}

// Most repeated density calls change the observed rank alone. Cache the
// complete normalizer only, never a partial sum or a failed evaluation.
inline Real normalizer(Law law, Real top) {
  static thread_local std::array<Real,4> last{};
  static thread_local Real value=0;
  const std::array<Real,4> key{{law.s,law.omega,law.v,top}};
  if (key==last) return value;
  const Real z=sum(law,1,top).logZ;
  if (std::isfinite(z)) {
    value=z;
    last=key;
  }
  return z;
}

inline double cdf(Law law, Real k, Real top, bool lower, bool logp) {
  if (k<1 || k>=top)
    return ((k>=top)==lower) ? (logp ? 0 : 1) : (logp ? special::kNegInf : 0);
  // Inverse sampling revisits the same ranks on each draw. Retain both
  // log tails under a bounded, per-thread cache, as in the PIG kernel.
  static thread_local std::map<std::array<Real,5>,special::LogTails> cache;
  const std::array<Real,5> key{{k,top,law.s,law.omega,law.v}};
  const auto hit=cache.find(key);
  if (hit!=cache.end()) return special::tail_probability(hit->second,lower,logp);
  const Real left=law.peak(1,k), right=law.peak(k+1,top);
  const Real a=sum(law,1,k).logZ, b=sum(law,k+1,top).logZ;
  const Real delta=law.relative(left,right)+(a-b);
  if (std::isnan(delta)) return special::kNaN;
  const double small=static_cast<double>(-std::abs(delta)-std::log1p(std::exp(-std::abs(delta))));
  const auto tails=special::tails_from_log(small,delta<=0);
  if (cache.size()>=4096) cache.clear();
  cache.emplace(key,tails);
  return special::tail_probability(tails,lower,logp);
}

} // namespace power_lattice
} // namespace cppunivariate
