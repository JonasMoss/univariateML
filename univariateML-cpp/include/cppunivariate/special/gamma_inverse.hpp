// Log quantile of the unit gamma distribution in two words, shared by the
// gamma, inverse gamma, loggamma, transformed gamma, Nakagami and Prentice
// families. Every caller exponentiates a multiple of log G, which turns an
// absolute error in log G into a relative error of the quantile, so rounding
// log G to one word costs about |log G|/2 ulps. A double-precision Newton
// solve supplies the start. A last step evaluates the tail residual with
// two-word logarithms and the caller's own p, a and x.
#pragma once
#include "../core/libm.hpp"
#include "compensated_log.hpp"
#include "normal_mills.hpp"
#include "tails.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>
namespace cppunivariate { namespace special { namespace gamma_inverse {
namespace two = compensated_log;
typedef two::Number Number;

// 2 atanh(z) for |z|<=0.2. The omitted tail is below 2e-33 |z|; one word
// suffices for coefficients multiplied by z^22 and smaller.
inline Number log_ratio_series(Number z) {
  constexpr std::array<Number,10> inverse{{
      {0.3333333333333333, 1.850371707708594e-17}, {0.2, -1.1102230246251566e-17},
      {0.14285714285714285, 7.93016446160826e-18}, {0.1111111111111111, 6.1679056923619804e-18},
      {0.09090909090909091, -2.523234146875356e-18}, {0.07692307692307693, -4.270088556250602e-18},
      {0.06666666666666667, 9.251858538542971e-19}, {0.058823529411764705, 8.163404592832033e-19},
      {0.05263157894736842, 2.921639538487254e-18}, {0.047619047619047616, 2.64338815386942e-18}}};
  const Number z2=two::multiply(z,z);
  double tail=0;
  for (int k=22;k>10;--k) tail=tail*z2.high+1.0/(2*k+1);
  Number sum{tail,0};
  for (int k=9;k>=0;--k) sum=two::add(inverse[k],two::multiply(z2,sum));
  const Number value=two::add(z,two::multiply(z,two::multiply(z2,sum)));
  return {2*value.high,2*value.low};
}
inline Number natural_log(Number x) {
  if (!(x.high>0) || !std::isfinite(x.high)) return {std::log(x.high),0};
  int exponent=0;std::frexp(x.high,&exponent);--exponent;
  if (std::scalbn(x.high,-exponent)>1.4142135623730951) ++exponent;
  const Number m{std::scalbn(x.high,-exponent),std::scalbn(x.low,-exponent)};
  const Number z=two::divide(two::add(m,{-1,0}),two::add(m,{1,0}));
  return two::add(log_ratio_series(z),two::multiply(two::log_two(),{double(exponent),0}));
}
// log(1+v), with relative accuracy near v=0.
inline Number log1p(Number v) {
  if (std::abs(v.high)<1e-290) return v;
  if (std::abs(v.high)>0.3) return natural_log(two::add({1,0},v));
  return log_ratio_series(two::divide(v,two::add({2,0},v)));
}
inline Number exponential(Number v) {
  const double e=std::exp(v.high);
  if (!std::isnormal(e)) return {e,0};
  return two::multiply({e,0},two::add({1,0},two::add(v,two::negative(natural_log({e,0})))));
}
inline Number expm1(Number v) {
  const double e=std::expm1(v.high);
  if (!(e>-0.75) || !std::isfinite(e)) return two::add(exponential(v),{-1,0});
  if (std::abs(e)<1e-290) return v;
  const Number error=two::add(v,two::negative(log1p({e,0})));
  return two::add({e,0},two::multiply(error,two::sum(1,e)));
}
// log Gamma(1+a)/a for a>0, with relative accuracy as a tends to zero.
inline Number lgamma1p_ratio(Number a) {
  if (a.high<=1.0/32) {
    constexpr std::array<double,15> c{{0.1695571769974082,-0.1440498967688461,0.12550966952474304,
        -0.11133426586956469,0.1000994575127818,-0.09095401714582904,0.083353840546109,
        -0.0769325164113522,0.07143294629536133,-0.06666870588242046,0.06250095514121304,
        -0.058823978658684585,0.055555767627403614,-0.05263167937961666,0.05000004769810169}};
    constexpr std::array<Number,5> d{{{-0.5772156649015329,4.942915152430645e-18},
        {0.8224670334241132,1.520336175199238e-17},{-0.40068563438653143,2.250747042487504e-18},
        {0.27058080842778454,1.1871280107138412e-17},{-0.20738555102867398,-4.099767328621813e-18}}};
    double tail=0;
    for (int k=14;k>=0;--k) tail=tail*a.high+c[k];
    Number sum{tail,0};
    for (int k=4;k>=0;--k) sum=two::add(d[k],two::multiply(a,sum));
    return sum;
  }
  Number y=two::add(a,{1,0}),product{1,0};
  while (y.high<40) {product=two::multiply(product,y);y=two::add(y,{1,0});}
  // Stirling through y^-19. At y>=40 the next term is below 2e-32.
  const Number t=two::divide({1,0},y);
  const double t2=t.high*t.high;
  const double tail=t.high*t2*(-1.0/360+t2*(1.0/1260+t2*(-1.0/1680+t2*(1.0/1188+t2*(-691.0/360360
      +t2*(1.0/156+t2*(-3617.0/122400+t2*(43867.0/244188-t2*174611.0/125400))))))));
  const Number series=two::add(two::multiply(t,{0.08333333333333333,4.625929269271485e-18}),{tail,0});
  Number value=two::multiply(two::add(y,{-0.5,0}),natural_log(y));
  value=two::add(value,two::negative(y));
  value=two::add(value,{0.9189385332046728,-3.8782941580672414e-17});
  value=two::add(value,series);
  if (product.high!=1) value=two::add(value,two::negative(natural_log(product)));
  return two::divide(value,a);
}

// Both log tails requested of a quantile. Neither is formed by rounding the
// other, and a natural probability never passes through a rounded logarithm.
struct Target { Number lower,upper; bool left,valid; };
inline Target target(double p,bool lower_tail,bool log_p) {
  Number small,large;
  bool requested_small;
  if (log_p) {
    if (!(p<=0)) return {{kNaN,0},{kNaN,0},false,false};
    requested_small=p<=-0.6931471805599453;
    const Number own{p,0};
    const Number other=p==0 ? Number{kNegInf,0} : requested_small
        ? log1p(two::negative(exponential(own))) : natural_log(two::negative(expm1(own)));
    small=requested_small?own:other;large=requested_small?other:own;
  } else {
    if (!(p>=0 && p<=1)) return {{kNaN,0},{kNaN,0},false,false};
    requested_small=p<=0.5;
    const double s=requested_small?p:1-p;
    small=s==0?Number{kNegInf,0}:natural_log({s,0});large=log1p({-s,0});
  }
  const bool left=requested_small==lower_tail;
  return left?Target{small,large,true,true}:Target{large,small,false,true};
}

// P(a,x) = x^a (1+a*s(x))/Gamma(1+a), s(x)=sum_{k>=1} (-x)^k/(k! (a+k)).
// Used for x<=8.5, where cancellation costs two-word s at most four digits.
inline double small_series(double a,double x) {
  double power=1,sum=0;
  for (int k=1;k<90;++k) {
    power*=-x/k;sum+=power/(a+k);
    if (std::abs(power)<1e-17*std::abs(sum)*(a+k)) break;
  }
  return sum;
}
inline Number small_series(Number a,double x) {
  Number power{1,0},sum{0,0};
  for (int k=1;k<120;++k) {
    power=two::divide(two::multiply(power,{-x,0}),{double(k),0});
    sum=two::add(sum,two::divide(power,two::add(a,{double(k),0})));
    if (std::abs(power.high)<1e-32*std::abs(sum.high)*(a.high+k)) break;
  }
  return sum;
}
// Solve lx+log1p(a*s(x))/a = log(P)/a+log Gamma(1+a)/a. The left side is
// concave in lx, so Newton from the left is monotone. The start drops s<=0.
inline Number small_quantile(double start,Number wanted,Number a) {
  double lx=std::min(start,std::log(8.0));
  if (lx<-60) return two::add(wanted,{std::exp(lx)/(a.high+1),0});
  bool converged=false;
  for (int i=0;i<100 && !converged;++i) {
    const double x=std::exp(lx),v=a.high*small_series(a.high,x);
    const double term=std::abs(v)<1e-17?small_series(a.high,x):std::log1p(v)/a.high;
    const double step=((wanted.high-lx)-term)*(1+v)*std::exp(x);
    const double next=std::min(lx+step,std::log(8.5));
    if (std::isnan(next)) return {kNaN,0};
    converged=std::abs(next-lx)<1e-9;lx=next;
  }
  if (!converged) return {kNaN,0};
  for (int i=0;i<4;++i) {
    const double x=std::exp(lx);
    const Number lx0=natural_log({x,0}),s=small_series(a,x),v=two::multiply(a,s);
    const Number term=std::abs(v.high)<1e-33?s:two::divide(log1p(v),a);
    const Number residual=two::add(two::add(wanted,two::negative(lx0)),two::negative(term));
    const double step=(residual.high+residual.low)*(1+v.high)*std::exp(x);
    // The neglected second-order term is at most step^2*x.
    if (step*step*(1+x)<1e-21) return two::add(lx0,{step,0});
    lx+=step;
  }
  return {kNaN,0};
}

// P/(x f) = sum_{k>=0} x^k/(a(a+1)...(a+k)), times a. All terms are positive.
inline Number lower_sum(Number a,double x,bool fine) {
  if (fine) {
    Number term{1,0},sum{1,0};
    for (int k=1;k<100000;++k) {
      term=two::divide(two::multiply(term,{x,0}),two::add(a,{double(k),0}));
      sum=two::add(sum,term);
      if (term.high<1e-22*sum.high && x<a.high+k) return sum;
    }
    return {kNaN,0};
  }
  double term=1,sum=1;
  for (int k=1;k<100000;++k) {
    term*=x/(a.high+k);sum+=term;
    if (term<1e-18*sum && x<a.high+k) return {sum,0};
  }
  return {kNaN,0};
}
// Q/f by the Legendre continued fraction, for x>a+1. The partial numerators
// are -k(k-a), all partial denominators of the ratios stay positive there.
inline Number upper_fraction(Number a,double x,bool fine) {
  if (fine) {
    Number b=two::add(two::sum(x,1),two::negative(a)),d=two::divide({1,0},b),h=d,c{0,0};
    for (int k=1;k<100000;++k) {
      const Number an=two::multiply({-double(k),0},two::add({double(k),0},two::negative(a)));
      b=two::add(b,{2,0});
      d=two::divide({1,0},two::add(two::multiply(an,d),b));
      c=k==1?b:two::add(b,two::divide(an,c));
      const Number delta=two::multiply(c,d);
      h=two::multiply(h,delta);
      if (!(h.high>0)) return {kNaN,0};
      if (std::abs((delta.high-1)+delta.low)<1e-22) return h;
    }
    return {kNaN,0};
  }
  double b=x+1-a.high,d=1/b,h=d,c=0;
  for (int k=1;k<100000;++k) {
    const double an=-double(k)*(k-a.high);
    b+=2;d=1/(an*d+b);c=k==1?b:b+an/c;
    const double delta=c*d;h*=delta;
    if (!(h>0)) return {kNaN,0};
    if (std::abs(delta-1)<2.3e-16) return {h,0};
  }
  return {kNaN,0};
}
// Quantiles above eight for shapes below the centered range. Newton in x:
// log P is concave, and log Q is concave for a>=1 and convex for a<1.
inline Number large_quantile(const Target &t,Number a,Number lg_ratio,double exponent) {
  const double z=t.left?-normal_upper_start(t.lower.high):normal_upper_start(t.upper.high);
  const double small=t.left?t.lower.high:t.upper.high;
  const double ah=a.high,cube=1-1/(9*ah)+z/(3*std::sqrt(ah));
  // Chernoff's bound encloses every upper quantile below 2*(L+a).
  const double cap=2*(ah-small)+10;
  double x=ah<1?std::log(ah)-small:ah*cube*cube*cube;
  if (!(cube>0.2) && t.left) x=std::exp(small/ah+lg_ratio.high);
  if (!(x>8)) x=8;
  if (!(x<cap)) x=cap;
  const Number lg=two::multiply(a,lg_ratio);
  // The complement keeps relative accuracy down to these upper tails. It
  // also avoids the continued fraction where that converges slowly.
  // One-word sums cost a few ulps over sqrt(a) in log G. That is invisible
  // in G itself for a>=300, but not in a high power of it.
  const bool fine=ah<300 || exponent>0.02*std::sqrt(ah);
  const bool from_lower=t.left || (ah>=1 && small>(fine?-12.0:-3.0));
  const Number wanted=from_lower?t.lower:two::add(t.upper,two::negative(natural_log(a)));
  bool converged=false;
  double lx=0;
  for (int i=0;i<200 && !converged;++i) {
    lx=std::log(x);
    const double s=from_lower?lower_sum({ah,0},x,false).high:upper_fraction({ah,0},x,false).high;
    const double base=(ah*lx-x)-lg.high+std::log(s);
    const double step=(base-wanted.high)*(from_lower?-s/ah:s);
    double next=x+x*step;
    if (std::isnan(next)) return {kNaN,0};
    next=std::max(from_lower?7.5:std::max(7.5,ah+1),next);
    if (!from_lower) next=std::min(next,cap);
    converged=std::abs(next-x)<=1e-9*x;x=next;
  }
  if (!converged) return {kNaN,0};
  for (int i=0;i<4;++i) {
    const Number lx0=natural_log({x,0});
    const Number s=from_lower?lower_sum(a,x,fine):upper_fraction(a,x,fine);
    Number base=two::add(two::multiply(a,lx0),{-x,0});
    base=two::add(two::add(base,two::negative(lg)),natural_log(s));
    const Number residual=two::add(base,two::negative(wanted));
    const double step=(residual.high+residual.low)*(from_lower?-s.high/ah:s.high);
    if (step*step*(1+std::sqrt(ah))<1e-21) return two::add(lx0,{std::log1p(step),0});
    x+=x*step;
  }
  return {kNaN,0};
}

// (exp(shape*w)-1-shape*w)/shape^2 in two words. Its rounding is the largest
// error in a log tail far from the center.
inline Number deviance(double w,double shape) {
  const Number z=two::multiply({shape,0},{w,0});
  if (std::abs(z.high)<0.02) {
    const Number square=two::multiply({w,0},{w,0});
    Number sum{0,0};
    for (int k=14;k>=3;--k) sum=two::divide(two::multiply(two::add({1,0},sum),z),{double(k),0});
    return two::multiply(square,two::multiply({0.5,0},two::add({1,0},sum)));
  }
  const Number top=two::add(expm1(z),two::negative(z));
  return two::divide(two::divide(top,{shape,0}),{shape,0});
}
// The tail of w beyond itself, seen from zero, over its density. In units of
// 1/max(1,|slope|) the exponent of the integrand grows at least linearly or
// quadratically with unit rate, so ten points on panels of width 3/2 reach
// rounding error. gamma_centered::log_tail bounds the same integral.
inline double centered_mills(double w,double shape) {
  if (std::abs(shape)<1e-30 && std::abs(shape*w)<1e-30) shape=0;
  const double z=shape*w,slope=w*gamma_centered::exprel(z),ew=std::exp(z);
  const double rate=std::max(1.0,std::abs(slope));
  if (!std::isfinite(rate) || !std::isfinite(ew)) return kNaN;
  // One integration by parts: 1/slope to a relative error ew/slope^2.
  if (rate>1e9 && (ew/rate)/rate<1e-17) return 1/rate;
  const gamma_centered::TailIntegrand f{w,shape,rate,w<0?-1.0:1.0,slope,ew};
  double sum=0,y=0;
  for (;y<150 && f.delta(y)<41;y+=1.5)
    sum+=gauss10([&](double v) { return f.value(v); },y,y+1.5);
  return y<150?sum/rate:kNaN;
}
// Newton displacement from w, on that log tail.
inline double centered_step(const Target &t,double w,double shape) {
  const double mills=centered_mills(w,shape);
  Number value=two::add(deviance(w,shape),{0.9189385332046728,-3.8782941580672414e-17});
  value=two::add(value,{gamma_centered::remainder(shape)-std::log(mills),0});
  value=two::add(value,w<0?t.lower:t.upper);
  const double step=(value.high+value.low)*mills;
  return w<0?step:-step;
}
// Quantile of w=log(G/a)/shape with a=1/shape^2, for |shape|<=1/4 of either
// sign (the lower tail of w). Both log tails are concave in w, so Newton
// approaches monotonically after at most one step. shape=0 is the normal law.
inline Number centered_quantile(const Target &t,double shape) {
  if (!t.valid) return {kNaN,0};
  const double small=t.left?t.lower.high:t.upper.high, q=std::abs(shape);
  const double width=std::sqrt(-small)*std::sqrt(2.0);
  // The deviance is at least w^2/2 on the exponential side of zero, and at
  // least exp(z)/(2*shape^2) for z=shape*w>=2. On the other side it is at
  // least w^2/(2*(1+|z|)).
  const bool steep=t.left==(shape<0);
  const double reach=steep
      ? std::min(width+1,q>0?(std::max(2.0,std::log(-small)+2*std::log(q)+std::log(2.0))+1)/q:kPosInf)
      : width+2*(-small)*q+1;
  double w=std::min(normal_upper_start(small),reach);
  if (t.left) w=-w;
  for (int i=0;i<200;++i) {
    const double step=centered_step(t,w,shape);
    if (std::abs(step)<std::max(1e-9,4e-16*std::abs(w))) return two::sum(w,step);
    double next=std::max(-reach,std::min(reach,w+step));
    if (std::isnan(next)) return {kNaN,0};
    w=next;
  }
  return {kNaN,0};
}
constexpr double centered_shape=1e5;

// log G in two words. Infinite log tails give the matching endpoint. NaN
// reports an unresolved solve, -Inf a logarithm beyond the binary64 range.
// The caller will multiply log G by about the given exponent.
inline Number log_quantile(const Target &t,Number a,double exponent=1) {
  if (!t.valid || !(a.high>0 && std::isfinite(a.high))) return {kNaN,0};
  if (t.lower.high==kNegInf) return {kNegInf,0};
  if (t.upper.high==kNegInf) return {kPosInf,0};
  if (a.high>=centered_shape) {
    const double shape=1/std::sqrt(a.high);
    return two::add(natural_log(a),two::multiply(centered_quantile(t,shape),{shape,0}));
  }
  const Number ratio=lgamma1p_ratio(a);
  // log(P)/a, through log(Q/a) where P rounds to one.
  const Number scaled=t.upper.high<-80
      ? two::negative(exponential(two::add(t.upper,two::negative(natural_log(a)))))
      : two::divide(t.lower,a);
  const Number wanted=two::add(scaled,ratio);
  if (!std::isfinite(wanted.high)) return {wanted.high,0};
  const double v=a.high*small_series(a.high,8);
  const double at_eight=std::log(8.0)+(std::abs(v)<1e-17?small_series(a.high,8):std::log1p(v)/a.high);
  if (wanted.high<=at_eight) return small_quantile(wanted.high,wanted,a);
  return large_quantile(t,a,ratio,exponent);
}

// scale*exp(v) for a two-word exponent.
inline double scaled_exponential(double scale,Number v) {
  if (std::isnan(v.high)) return kNaN;
  if (std::isfinite(v.high)) {
    const double e=std::exp(v.high),factor=libm::fma(e,v.low,e),result=scale*factor;
    if (std::isnormal(e) && std::isnormal(result)) return result;
    v=two::add(natural_log({scale,0}),v);
    if (std::abs(v.high)<800) {
      // Scale once at the end, so that a subnormal result rounds once.
      const int exponent=static_cast<int>(std::floor(v.high/0.6931471805599453+0.5));
      const Number r=two::add(v,two::negative(two::multiply(two::log_two(),{double(exponent),0})));
      const double m=std::exp(r.high);
      return std::scalbn(libm::fma(m,r.low,m),exponent);
    }
  }
  return v.high<0?0:kPosInf;
}
} // namespace gamma_inverse
inline double gamma_log_quantile(double p,double a,bool lower,bool log_p) {
  return gamma_inverse::log_quantile(gamma_inverse::target(p,lower,log_p),{a,0}).high;
}
} }
