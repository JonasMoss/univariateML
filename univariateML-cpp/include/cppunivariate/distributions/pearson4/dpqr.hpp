#pragma once
#include "../../core/libm.hpp"
#include "kernel.hpp"
#include "../lst/dpqr.hpp"
#include "../../special/tails.hpp"

namespace cppunivariate { namespace pearson4_detail {

// Reciprocal series for the outward tail, with b = 1/|z|. Terms include
// b^j so neither a large nu nor a large m requires forming its powers.
inline Real series(const Kernel& f,Real t) {
  const Real s=t>0 ? 1 : -1, e=std::exp(-std::abs(t)), b=2*e/(1-e*e);
  const Real v=s*f.nu*b;
  Real prev=1, c=v, sum=1+c*(f.a/(f.a+1));
  for (int j=1;j<40;++j) {
    const Real next=(v*c-((f.a+j)*b)*b*prev)/(j+1);
    prev=c;
    c=next;
    sum+=c*(f.a/(f.a+j+1));
  }
  const Real logh=f.transformed(t);
  return logh+(2*f.m-1)*std::log1p(b*b)/2-s*f.nu*std::atan(b)
      +std::log(sum)-std::log(f.a);
}

inline Real panel(const Kernel& f,Real t,Real step,Real height) {
  constexpr std::array<Real,8> x{{.09501250983763744,.28160355077925891,.45801677765722739,
      .61787624440264375,.75540440835500303,.86563120238783174,.94457502307323258,.98940093499164993}};
  constexpr std::array<Real,8> w{{.18945061045506850,.18260341504492359,.16915651939500254,
      .14959598881657673,.12462897125553387,.095158511682492785,.06225352393864789,.027152459411754095}};
  Real total=0;
  for (int j=0;j<8;++j)
    total+=w[j]*(std::exp(f.transformed(t+step*((1-x[j])/2))-height)
                +std::exp(f.transformed(t+step*((1+x[j])/2))-height));
  return std::abs(step)*total/2;
}

// Integrate away from the mode. On each side the integrand decreases.
// Stop at a finite endpoint, the reciprocal series, or a negligible
// remaining bound (length times last height plus the series tail).
inline Real outward(const Kernel& f,Real start,int side,Real end=INFINITY) {
  const Real cut=std::asinh(16*(1+std::abs(f.nu)+std::sqrt(f.m)));
  const bool finite=std::isfinite(end);
  if (!finite && side*start>=cut) return series(f,start);
  if (!finite) end=side*cut;
  if (start==end) return -INFINITY;
  const Real height=f.transformed(start);
  if (!std::isfinite(height)) return height;
  const Real rest=finite ? -INFINITY : series(f,end);
  Real sum=0,t=start;
  for (int i=0;i<4096;++i) {
    const Real h=std::cosh(t);
    const Real slope=std::abs(f.a*std::tanh(t)+f.nu/h);
    const Real width=std::min({std::abs(end-t),Real(.75),4/(std::sqrt(f.a)+slope)});
    if (width==0 || t+side*width==t) return NAN;
    const Real next=width==std::abs(end-t) ? end : t+side*width;
    sum+=panel(f,t,next-t,height);
    t=next;
    if (t==end || (sum>0 && f.transformed(t)-height+std::log(std::abs(end-t))<std::log(sum)-42)) {
      const Real value=height+std::log(sum);
      if (rest==-INFINITY) return value;
      return std::max(value,rest)+std::log1p(std::exp(-std::abs(value-rest)));
    }
  }
  return NAN;
}

inline Real logtail(const Kernel& f,Real t,bool lower) {
  const int s=t<f.mode ? -1 : 1;
  Real small=outward(f,t,s);
  if (std::isnan(small)) return NAN;
  if (small>-Real(.5)) {
    // Close to m=1/2 the mode in t can have almost all the mass on
    // one side. Integrate across it instead of losing the other tail.
    const Real a=outward(f,f.mode,-s);
    const Real b=outward(f,f.mode,s,t);
    if (std::isnan(a) || std::isnan(b)) return NAN;
    const Real other=std::max(a,b)+std::log1p(std::exp(-std::abs(a-b)));
    return lower==(s>0) ? other : special::log1mexp(other);
  }
  return lower==(s<0) ? small : special::log1mexp(small);
}

inline Real coordinate(double x,double location,double scale) {
  const Real z=(Real(x)-location)/scale;
  if (std::isfinite(z)) return std::asinh(z);
  return std::copysign(special::log_abs_difference(x,location)-std::log(scale)+log2p,z);
}

inline double project(Real t,Real location,Real scale) {
  if (std::abs(t)<20) return libm::fma(scale,std::sinh(t),location);
  return location+std::copysign(std::exp(std::log(scale)+std::abs(t)-log2p),t);
}

} // namespace pearson4_detail
namespace distributions {
inline double dpearson4(double x,double location,double scale,double m,double nu,bool log) {
  namespace p=pearson4_detail;
  if (!p::valid(location,scale,m,nu) || std::isnan(x)) return special::kNaN;
  if (std::isinf(x)) return log ? special::kNegInf : 0;
  const p::Kernel f(m,nu);
  const p::Real z=(p::Real(x)-location)/scale;
  const p::Real t=p::coordinate(x,location,scale);
  const p::Real ld=std::isfinite(z) ? f.peak+f.logratio(z)-std::log(p::Real(scale)) :
      f.transformed(t)-std::abs(t)+p::log2p-std::log(p::Real(scale));
  return log ? ld : std::exp(ld);
}
inline double ppearson4(double q,double location,double scale,double m,double nu,
                        bool lower_tail,bool log_p) {
  namespace p=pearson4_detail;
  if (!p::valid(location,scale,m,nu) || std::isnan(q)) return special::kNaN;
  if (std::isinf(q)) {
    const bool zero=(q<0)==lower_tail;
    return log_p ? (zero ? special::kNegInf : 0) : (zero ? 0 : 1);
  }
  const p::Kernel f(m,nu);
  const auto lp=p::logtail(f,p::coordinate(q,location,scale),lower_tail);
  return log_p ? lp : std::exp(lp);
}
inline double qpearson4(double p,double location,double scale,double m,double nu,
                        bool lower_tail,bool log_p) {
  namespace d=pearson4_detail;
  if (!d::valid(location,scale,m,nu)) return special::kNaN;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  if (std::isinf(tails.lower)) return special::kNegInf;
  if (std::isinf(tails.upper)) return special::kPosInf;
  if (nu==0 && tails.lower==tails.upper) return location;
  const d::Kernel f(m,nu);
  const bool lower=tails.lower<=tails.upper;
  const d::Real target=lower ? tails.lower : tails.upper;
  // Beyond |t|=1460 even the smallest positive double scale overflows.
  d::Real lo=-1460, hi=1460, t=f.mode;
  for (int i=0;i<160;++i) {
    const d::Real y=d::logtail(f,t,lower);
    if (std::isnan(y)) return special::kNaN;
    const d::Real gap=lower ? y-target : target-y;
    if (gap==0) return d::project(t,location,scale);
    if (gap<0) lo=t;
    else hi=t;
    if (hi-lo<=8*std::numeric_limits<d::Real>::epsilon()*std::max(d::Real(1),std::abs(t)))
      return d::project((lo+hi)/2,location,scale);
    const d::Real step=gap*std::exp(y-f.transformed(t));
    d::Real next=t-step;
    if (next==t && std::isfinite(step)) return d::project(t,location,scale);
    if (!(next>lo && next<hi) || i%5==4) next=(lo+hi)/2;
    t=next;
  }
  return special::kNaN;
}

template<typename Rng>
inline double rpearson4(Rng& rng,double location,double scale,double m,double nu) {
  namespace p=pearson4_detail;
  if (!p::valid(location,scale,m,nu)) return special::kNaN;
  const p::Kernel f(m,nu);
  const p::Real b=2*std::min(m,1.), d0=std::sqrt(b), h=std::hypot(p::Real(1),f.r);
  const p::Real w=h/std::sqrt(2*f.m);
  // Pareto envelope in mode and curvature units, valid also for m<1.
  for (int j=0;j<10000;++j) {
    const p::Real u=rng.runif(0,1), v=rng.runif(0,1), coin=rng.runif(0,1);
    if (!(u>0 && u<1 && v>0 && v<1)) continue;
    const p::Real a=-std::log(u)/(b-1), s=coin<.5 ? -1 : 1;
    if (a>std::log(std::numeric_limits<p::Real>::max())-5-std::abs(std::log(w))) {
      // For a very heavy tail the large log powers cancel analytically.
      const p::Real limit=2*f.m*(std::log(h/(w*d0))-1)
          -f.nu*s*std::atan2(p::Real(1),-s*f.r);
      if (std::log(v)<=limit) return p::project(s*(a+std::log(w*d0)+p::log2p),location,scale);
      continue;
    }
    const p::Real z=s*w*d0*std::expm1(a)-f.r;
    if (std::log(v)<=f.logratio(z)+b*(a-1)) return libm::fma(p::Real(scale),z,p::Real(location));
  }
  return special::kNaN;
}

} } // namespace cppunivariate::distributions
