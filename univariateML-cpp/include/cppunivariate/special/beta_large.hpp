// Tails and quantiles of the beta law when both shapes are large.
//
// The continued fraction behind the incomplete beta needs about sqrt(shape)
// terms, loses digits as it grows (1e-10 relative near shape 1e10) and stops at
// an iteration cap beyond, returning wrong values without a signal. Here the
// cost and the relative error do not depend on the shapes.
//
// With n=a+b and x the coordinate, the log odds has density
//   sqrt(a*b/(2*pi*n)) * exp(r(n)-r(a)-r(b) - D(a,u)-D(b,v)),
// r the Stirling remainder, D(c,u)=c*(u-log1p(u)), u=(n*x-a)/a, v=-(n*x-a)/b.
// Seen from x, the upper tail over this density is the integral over s>0 of
//   exp(-slope*s-n*h(s)), slope=n*x-a, h(s)=log1p(x*expm1(s))-x*s>=0,
// with h convex. In units of 1/max(slope,sqrt(n*x*(1-x))) the exponent grows at
// least linearly or quadratically with about unit rate.
#pragma once
#include "compensated_log.hpp"
#include "gamma_inverse.hpp"
#include "normal_mills.hpp"
#include "tails.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
namespace cppunivariate { namespace special { namespace beta_large {
typedef compensated_log::Number Number;

constexpr double smallest_shape=1e5;
inline bool applies(double a,double b) {return std::min(a,b)>=smallest_shape;}

// (u-log1p(u))/u^2 for u>-1.
inline double deviance_ratio(double u) {
  if (std::abs(u)>0.25) return (u-std::log1p(u))/u/u;
  double power=1,sum=0;
  for (int k=2;k<40;++k) {
    const double term=power/k;
    sum+=term;
    if (std::abs(term)<1e-17*sum) break;
    power*=-u;
  }
  return sum;
}
struct Point {
  double x,y;         // coordinate and complement
  double slope;       // n*x-a
  Number penalty;     // D(a,u)+D(b,v), one word unless stated otherwise
};
inline double penalty_term(double shape,double u,double log_ratio) {
  return u<-0.5 ? shape*(u-log_ratio) : scaled_positive_deviance(shape,u);
}
// D(shape,u) in two words. Far from the center its rounding is the largest
// error of a log tail. log_ratio is log1p(u), formed without cancellation.
inline Number fine_penalty(double shape,Number u,Number log_ratio) {
  // The difference would lose relative accuracy here, where D is below 1e-13
  // of shape*|u| and one word suffices.
  if (std::abs(u.high)<1e-13) return {scaled_positive_deviance(shape,u.high),0};
  return compensated_log::multiply({shape,0},
      compensated_log::add(u,compensated_log::negative(log_ratio)));
}
// From a coordinate and its complement, both in two words. The penalty has two.
inline Point from_coordinate(Number x,Number y,double a,double b) {
  namespace two=compensated_log;
  const Number n=two::sum(a,b);
  // The smaller product cancels its own shape, so it carries the offset best.
  const bool lower=x.high<=y.high;
  const Number product=two::multiply(n,lower?x:y);
  const Number offset=two::add(product,{lower?-a:-b,0});
  const double slope=lower?offset.high+offset.low:-(offset.high+offset.low);
  const auto part=[&](double shape,Number coordinate,bool own) {
    const Number u=two::divide(own?offset:two::negative(offset),{shape,0});
    const Number ratio=u.high<-0.5
        ? gamma_inverse::natural_log(two::multiply(coordinate,two::divide(n,{shape,0})))
        : gamma_inverse::log1p(u);
    return fine_penalty(shape,u,ratio);
  };
  return {x.high,y.high,slope,two::add(part(a,x,lower),part(b,y,!lower))};
}
// From the log odds log(a/b)+d.
inline Point from_offset(double d,double a,double b) {
  if (d>0) {
    const Point p=from_offset(-d,b,a);
    return {p.y,p.x,-p.slope,p.penalty};
  }
  const double n=a+b,p=a/n,q=b/n,h=std::expm1(d),e=std::exp(d);
  const double shifted=p*h,total=shifted>-0.5?1+shifted:q+p*e;
  const double log_total=shifted>-0.5?std::log1p(shifted):std::log(total);
  const double u=q*h/total,v=-shifted/total;
  return {p*e/total,q/total,a*u,{penalty_term(a,u,d-log_total)+scaled_positive_deviance(b,v),0}};
}
// The same with a two-word offset, coordinates and penalty.
struct FinePoint { Number x,y,penalty; };
inline FinePoint fine_from_offset(Number d,double a,double b) {
  namespace two=compensated_log;
  if (d.high>0) {
    const FinePoint p=fine_from_offset(two::negative(d),b,a);
    return {p.y,p.x,p.penalty};
  }
  const Number n=two::sum(a,b),p=two::divide({a,0},n),q=two::divide({b,0},n);
  const Number h=gamma_inverse::expm1(d),e=gamma_inverse::exponential(d);
  const Number shifted=two::multiply(p,h),total=two::add(q,two::multiply(p,e));
  const Number log_total=shifted.high>-0.5?gamma_inverse::log1p(shifted):gamma_inverse::natural_log(total);
  const Number u=two::divide(two::multiply(q,h),total),v=two::negative(two::divide(shifted,total));
  return {two::divide(two::multiply(p,e),total),two::divide(q,total),
      two::add(fine_penalty(a,u,two::add(d,two::negative(log_total))),
               fine_penalty(b,v,two::negative(log_total)))};
}
// mills is the tail over the density of the log odds; log=centered-penalty.
struct Tail { double log,natural,mills,centered; };
// One tail at a point, meant for slope pointing outwards or nearly so.
inline Tail tail(const Point &at,double a,double b,bool lower) {
  const double n=a+b,p=lower?at.y:at.x,q=lower?at.x:at.y,slope=lower?-at.slope:at.slope;
  const double width=std::sqrt(n*p)*std::sqrt(q),rate=std::max(slope,width);
  if (!(rate>0 && std::isfinite(rate)) || slope<-3*width) return {kNaN,kNaN,kNaN,kNaN};
  const double unit=slope/rate;
  // h is c*r^2*(g(r)-c*g(c*r)) with g the deviance ratio. The second term is
  // at most about half the first, and the factored square cannot underflow.
  const bool direct=p<=0.5;
  const double c=direct?p:q;
  const auto exponent=[&](double y) {
    const double r=std::expm1(direct?y/rate:-y/rate);
    return unit*y+((n*c)*r)*r*(deviance_ratio(r)-c*deviance_ratio(c*r));
  };
  double sum=0,y=0;
  for (;y<150 && !(exponent(y)>41);y+=1.5)
    sum+=gauss10([&](double v) {return std::exp(-exponent(v));},y,y+1.5);
  if (!(y<150)) return {kNaN,kNaN,kNaN,kNaN};
  const double mills=sum/rate;
  const double factor=0.3989422804014326779*std::sqrt((std::min(a,b)/n)*std::max(a,b))*mills;
  const double other=density_stirling_remainder(n)-density_stirling_remainder(a)
      -density_stirling_remainder(b)-at.penalty.low;
  const double centered=std::log(factor)+other;
  // The low word of a huge penalty is itself huge, so test for underflow first.
  const double leading=std::exp(-at.penalty.high);
  return {centered-at.penalty.high,leading>0?factor*leading*std::exp(other):0,mills,centered};
}
// I_x(a,b) or its complement at 0<x<1.
inline double natural_tail(double x,double a,double b,bool lower) {
  const Point at=from_coordinate({x,0},compensated_log::sum(1,-x),a,b);
  const bool small_lower=at.slope<=0;
  const double small=tail(at,a,b,small_lower).natural;
  return lower==small_lower?small:1-small;
}
// Offset d of the log odds from log(a/b) at which the lower or upper tail has
// this logarithm, for log tails of at most about log(1/2). Both log tails are
// concave in d, so Newton is monotone after at most one step. The last step
// forms its residual, and the result, in two words.
inline Number quantile_offset(Number target,bool lower,double a,double b) {
  const double log_tail=target.high;
  if (!(log_tail<0) || !std::isfinite(log_tail) || !std::isfinite(a+b)) return {kNaN,0};
  const double spread=std::sqrt(1/a+1/b);
  double d=normal_upper_start(log_tail)*spread; // outward distance
  for (int i=0;i<200;++i) {
    const Tail t=tail(from_offset(lower?-d:d,a,b),a,b,lower);
    const double residual=t.log-log_tail,next=d+residual*t.mills;
    if (std::isnan(next)) return {kNaN,0};
    if (std::abs(residual)<=std::max(1e-9,8*std::numeric_limits<double>::epsilon()*std::abs(log_tail))) {
      const double at=lower?-d:d;
      const FinePoint fine=fine_from_offset({at,0},a,b);
      const Number gap=compensated_log::add(fine.penalty,target);
      const double step=((t.centered-gap.high)-gap.low)*t.mills;
      return std::isfinite(step)?compensated_log::sum(at,lower?-step:step):Number{lower?-next:next,0};
    }
    d=std::max(next,-spread);
  }
  return {kNaN,0};
}
} } }
