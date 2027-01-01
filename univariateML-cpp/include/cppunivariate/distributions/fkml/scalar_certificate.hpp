#pragma once
#include "../../core/libm.hpp"
#include "search.hpp"
#include <cfenv>

// See dev/research/fkml/scalar_certificate.md for the real-arithmetic argument and error
// bounds. The numerical inverse only proposes a bracket. Its answers
// never determine a certified sign without an independent interval check.
namespace cppunivariate {
namespace fkml {
namespace scalar_certificate {

struct Box {
  long double lo, hi;
  Box(long double x) : lo(x), hi(x) {}
  Box(long double l, long double h) : lo(l), hi(h) {}
  bool valid() const { return lo<=hi && std::isfinite(lo) && std::isfinite(hi); }
};

inline long double down(long double x) { return std::nextafter(x,-INFINITY); }
inline long double up(long double x) { return std::nextafter(x,INFINITY); }
inline Box operator+(Box x, Box y) { return {down(x.lo+y.lo),up(x.hi+y.hi)}; }
inline Box operator-(Box x, Box y) { return {down(x.lo-y.hi),up(x.hi-y.lo)}; }
inline Box operator*(Box x, Box y) {
  if (!x.valid() || !y.valid()) return NAN;
  const auto p={x.lo*y.lo,x.lo*y.hi,x.hi*y.lo,x.hi*y.hi};
  return {down(std::min(p)),up(std::max(p))};
}
inline Box operator/(Box x, Box y) {
  if (!(y.lo>0) || !y.valid()) return NAN;
  return x*Box(down(1/y.hi),up(1/y.lo));
}

inline Box log_mantissa(long double x) {
  // x in [1/2,1]. Sum the first 24 odd powers in -2 atanh(t).
  const Box t=(1-Box(x))/(1+Box(x)), t2=t*t;
  Box sum=0;
  for (int i=47;i>=1;i-=2) sum=Box(1)/i+t2*sum;
  return Box(-2)*t*sum+Box(-1e-23L,1e-23L);
}
inline Box logarithm(long double x) {
  if (!(x>0) || !std::isfinite(x)) return NAN;
  int e;
  const long double m=std::frexp(x,&e);
  static const Box minus_log_two=log_mantissa(.5L);
  return log_mantissa(m)-e*minus_log_two;
}

// T_t(u) and u^t. Evaluate expm1 by a Taylor polynomial after reduction
// to [-1/2,1/2], retaining the linear factor even at shape zero.
struct Power { Box transform, value; };
inline Power power(Box u, long double t) {
  if (t==1) return {u-1,u};
  const Box l{logarithm(u.lo).lo,logarithm(u.hi).hi};
  if (t==0) return {l,1};
  Box w=t*l;
  if (!w.valid() || w.lo < -128 || w.hi > .5L) return {NAN,NAN};
  int halves=0;
  while (w.lo<-.5L) { w=w*.5L; ++halves; }
  Box h=1;
  for (int i=24;i>=2;--i) h=1+w*h/i;
  h=h+Box(-1e-29L,1e-29L);
  Box transform=l*h*std::ldexp(1.L,-halves);
  for (int i=0;i<halves;++i) transform=transform*(2+t*transform);
  return {transform,1+t*transform};
}

struct Eval { Box q, d, score; };
inline Eval point(long double u, double a, double b) {
  const Box v=1-Box(u);
  const auto l=power(u,a), r=power(v,b);
  const Box left=a==1 ? Box(1) : l.value/u, right=r.value/v;
  const Box d=left+right;
  const Box numerator=(a==1 ? Box(0) : (1-Box(a))*left/u)-(1-Box(b))*right/v;
  return {l.transform-r.transform,d,numerator/(d*d)};
}

// Work on the smaller probability side. Reflect the spatial score back
// after the inverse check. Return a hull for the density denominator D
// using monotonicity of its individual terms.
inline bool observation(double x, double mu, double sigma, double a, double b,
                        Box z, Box& score, Box& log_d) {
  const auto guess=fkml_detail::inverse(x,mu,sigma,a,b);
  if (!guess.left) { std::swap(a,b); z=0-z; }
  const long double p=std::exp(guess.log_small);
  if (!(p>=0 && p<=.51L)) return false;
  for (long double rel : {1e-15L,1e-13L,1e-11L,1e-9L,1e-7L}) {
    const long double margin=rel*(a==1 ? 1 : p);
    const long double lo=std::max(0.L,p-margin), hi=p+margin;
    if (lo==0 && a!=1) continue;
    const auto l=point(lo,a,b), r=point(hi,a,b);
    if (!l.q.valid() || !r.q.valid() || !l.score.valid() || !r.score.valid() ||
        !((lo==0 || l.q.hi<z.lo) && r.q.lo>z.hi)) continue;
    score={r.score.lo,l.score.hi};
    if (!guess.left) score=0-score;
    const Box u{lo,hi}, v=1-u;
    const Box d=(a==1 ? Box(1) : power(u,a).value/u)+power(v,b).value/v;
    log_d={logarithm(d.lo).lo,logarithm(d.hi).hi};
    return score.valid() && log_d.valid();
  }
  return false;
}

struct Value { Box score=0, ll=0; };
inline bool evaluate(span x, double mu, double sigma, double a, double b,
                     bool scale, Value& v) {
  const auto log_s=logarithm(sigma);
  for (double y : x) {
    const Box z=(Box(y)-mu)/sigma;
    Box g=0, log_d=0;
    if (!observation(y,mu,sigma,a,b,z,g,log_d)) return false;
    v.score=v.score-(scale ? 1+z*g : g);
    v.ll=v.ll-log_s-log_d;
  }
  return v.ll.valid() && v.score.valid();
}

// Floating-point proposal sign only. A positive sign suggests increasing
// the free coordinate. An inadmissible scale is below the feasible set.
inline int proposal(span x, double mu, double sigma, double a, double b, bool scale) {
  long double sum=0;
  for (double y : x) {
    const auto inv=fkml_detail::inverse(y,mu,sigma,a,b);
    if (!std::isfinite(inv.log_density))
      return scale || y>mu ? 1 : -1;
    const long double p=std::exp(inv.log_small);
    const long double u=inv.left ? p : 1-p, v=inv.left ? 1-p : p;
    const long double d=std::exp(-inv.log_density)/sigma;
    const long double g=((a==1 ? 0 : (1-a)*libm::pow(u,a-2))-
                         (b==1 ? 0 : (1-b)*libm::pow(v,b-2)))/(d*d);
    sum-=scale ? 1+(static_cast<long double>(y)-mu)*g/sigma : g;
  }
  return (sum>0)-(sum<0);
}

inline FitResult check(span x, double left, double right, FitResult fit,
                       bool scale, double tol, int limit) {
#if defined(__FAST_MATH__)
  return fit;
#endif
  if (fit.status!=FitStatus::uncertified || !std::numeric_limits<long double>::is_iec559 ||
      std::numeric_limits<long double>::digits<64 || std::fegetround()!=FE_TONEAREST ||
      fit.a<0 || fit.b<0 || (fit.a==1 && fit.b==1) || limit-fit.evaluations<50)
    return fit;
  const double unit=scale ? fit.sigma : std::min(1.,fit.sigma);
  const double start=scale ? fit.sigma : fit.mu;
  double low=start-.01*unit, high=start+.01*unit;
  if (!(std::isfinite(low) && std::isfinite(high) && low<high)) return fit;
  const auto feasible=[&](double mu, double sigma) {
    return fkml_detail::valid(mu,sigma,fit.a,fit.b) &&
        holds_detail::within(left,mu,sigma,fit.a) &&
        holds_detail::within(-right,-mu,sigma,fit.b);
  };
  double centre=start;
  for (int i=0;i<46;++i) {
    const double t=low+(high-low)/2;
    if (t==low || t==high) break;
    const double mu=scale ? fit.mu : t, sigma=scale ? t : fit.sigma;
    ++fit.evaluations;
    const int sign=proposal(x,mu,sigma,fit.a,fit.b,scale);
    if (feasible(mu,sigma)) centre=t;
    if (!sign) break;
    if (sign>0) low=t;
    else high=t;
  }
  const double mu=scale ? fit.mu : centre, sigma=scale ? centre : fit.sigma;
  if (!feasible(mu,sigma)) return fit;
  const double radius=.25*std::min(tol,(fit.a==1 || fit.b==1) ? 1e-12 : 1e-10)*(scale ? sigma : unit);
  const double lo=centre-radius, hi=centre+radius;
  if (!(lo<centre && centre<hi && std::isfinite(lo) && std::isfinite(hi))) return fit;
  const long double distance=std::max((Box(centre)-lo).hi,(Box(hi)-centre).hi);
  if (distance>(Box(tol)*(scale ? lo : unit)).lo) return fit;
  for (double t : {lo,hi}) {
    const double m=scale ? mu : t, s=scale ? t : sigma;
    if (!feasible(m,s)) continue; // Centre feasible, so this is a support bound.
    Value side;
    ++fit.evaluations;
    if (!evaluate(x,m,s,fit.a,fit.b,scale,side) ||
        !(t==lo ? side.score.lo>0 : side.score.hi<0)) return fit;
  }
  Value point;
  ++fit.evaluations;
  if (!evaluate(x,mu,sigma,fit.a,fit.b,scale,point)) return fit;
  // Concavity in location or reciprocal scale gives a tangent bound.
  const Box gain=Box(std::max(std::abs(point.score.lo),std::abs(point.score.hi)))*
                 distance/(scale ? lo : sigma);
  long double ll=0;
  ++fit.evaluations;
  for (double y : x) ll+=distributions::dfkml(y,mu,sigma,fit.a,fit.b,true);
  const double reported=ll;
  const Box error=Box(point.ll.lo,(point.ll+gain).hi)-reported;
  if (!error.valid() || std::max(std::abs(error.lo),std::abs(error.hi))>9e-11L) return fit;
  return {FitStatus::certified,mu,sigma,fit.a,fit.b,reported,fit.evaluations};
}

}  // namespace scalar_certificate
}  // namespace fkml
}  // namespace cppunivariate
