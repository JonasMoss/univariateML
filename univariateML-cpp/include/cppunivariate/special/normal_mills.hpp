// Natural-scale normal Mills ratio M(t)=Q(t)/phi(t) and its differences,
// for convolutions whose two normal terms nearly cancel.
#pragma once
#include "../core/libm.hpp"
#include "tails.hpp"
#include <algorithm>
#include <array>
#include <cmath>
namespace cppunivariate { namespace special {

// Accurate to a few ulps. Below zero it grows as exp(t*t/2).
inline double normal_mills(double t) {
  if (t<0) return 2.5066282746310005024*std::exp((0.5*t)*t)-normal_mills(-t);
  if (t<8) {
    // Restore the rounding of t*t, which exp would amplify.
    const double square=t*t,low=libm::fma(t,t,-square),e=std::exp(0.5*square);
    return 2.5066282746310005024*libm::fma(e,0.5*low,e)*normal_upper(t);
  }
  double r=0;
  for (int k=t<30?80:16;k>=1;--k) r=k/(t+r);
  return 1/(t+r);
}
// Ten-point Gauss-Legendre rule on [a,b].
template <typename F>
inline double gauss10(F f,double a,double b) {
  constexpr std::array<double,5> node{{0.14887433898163121088,0.43339539412924719080,
      0.67940956829902440623,0.86506336668898451073,0.97390652851717172008}};
  constexpr std::array<double,5> weight{{0.29552422471475287017,0.26926671930999635509,
      0.21908636251598204400,0.14945134915058059315,0.066671344308688137594}};
  const double half=(b-a)/2,center=a+half;
  double sum=0;
  for (int i=0;i<5;++i) sum+=weight[i]*(f(center-half*node[i])+f(center+half*node[i]));
  return half*sum;
}
// M(t)-M(t+d) for t>=-1, d>=0. Where the subtraction cancels, integrate
// exp(-t*y-y*y/2)*(1-exp(-d*y)) over y>0. The integrand is positive. Panels
// end where the exponent passes 41; at panel width 3/max(t,2) the ten-point
// rule's remainder is below 1e-18 of the integral.
inline double normal_mills_difference(double t,double d) {
  const double first=normal_mills(t),second=normal_mills(t+d);
  if (second<0.6*first) return first-second;
  const double width=3/std::max(t,2.0);
  double sum=0;
  for (double y=0;(t+0.5*y)*y<41;y+=width)
    sum+=gauss10([&](double v) { return -std::exp(-(t+0.5*v)*v)*std::expm1(-d*v); },y,y+width);
  return sum;
}
// Rational start for the z>=0 whose upper normal tail has this logarithm,
// within 5e-4 for log tails below -log(2).
inline double normal_upper_start(double log_tail) {
  const double t=std::sqrt(-2*log_tail);
  return std::max(0.0,t-(2.30753+0.27061*t)/(1+t*(0.99229+0.04481*t)));
}
// location+scale*(z+low), rounded once where the parts are finite.
inline double location_scale_sum(double location,double scale,double z,double low) {
  const double product=scale*z,sum=location+product;
  if (!std::isfinite(product) || !std::isfinite(sum)) return 2*(location/2+(scale/2)*z);
  return sum+(addition_residual(location,product,sum)+(libm::fma(scale,z,-product)+scale*low));
}
} }
