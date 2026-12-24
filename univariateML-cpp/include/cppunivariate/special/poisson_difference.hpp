// Tails of a difference of two Poisson counts, for the Skellam law and for
// large Poisson counts.
#pragma once
#include "compensated_log.hpp"
#include "constants.hpp"
#include "gamma_centered.hpp"
#include "tails.hpp"
#include <algorithm>
#include <cmath>
namespace cppunivariate { namespace special {
// P(X-Y>=m) for independent Poisson counts with rates a and b, from the
// generating function on a circle. The cost and the relative error do not
// depend on the rates. A zero rate gives the Poisson tails: b=0 with m>0 the
// upper one, a=0 with m<0 the lower one of Y.
//
// With s=c+it and c>0 the tail is the mean over t in [-pi,pi] of
//   exp(a*(e^s-1)+b*(e^-s-1)-m*s)/(1-e^-s).
// Put A=a*e^c, B=b*e^-c. On the circle the exponent is
//   E(c)-2*(A+B)*sin(t/2)^2+i*((A-B)*sin(t)-m*t), and
//   E(c)=a*(e^c-1-c)+b*(e^-c-1+c)-c*excess, excess=m-(a-b).
// At the saddle A-B=m, so nothing large cancels and the terms fall like a
// normal density with variance A+B, whatever the rates are.
//
// The equally spaced sum over N points is exact up to aliasing: it adds
// e^(j*c*N) times the tail at m+j*N for every nonzero integer j. Relative to
// exp(E) these are sums over the tilted law, which is again Skellam with mean
// m and variance V=A+B at the saddle. Bernstein's inequality at distance N
// gives the first bound on N, for e^-44. For j<0 the weights e^(-c*i) also
// allow about exp(c*c*V/2-c*N) from i near N, hence the second bound.
// At most about fifty terms remain, because the sum stops at e^-45.
//
// excess is supplied in two words: at large rates m alone is too coarse.
struct DifferenceTail { double log,natural; };
inline DifferenceTail poisson_difference_tail(double m,compensated_log::Number excess,double a,double b) {
  const double x=excess.high+excess.low;
  const double r=std::hypot(m,2*std::sqrt(a)*std::sqrt(b)); // A+B at the saddle
  if(!std::isfinite(r)) return {kNaN,kNaN};
  double A=m>=0 ? .5*m+.5*r : (a/(.5*r-.5*m))*b, B=m>=0 ? (a/A)*b : .5*r-.5*m;
  // e^c-1=2*x/(2*a-m+r) cancels only for m>2*a, where A/a is far from one.
  // The sum is halved where it could overflow.
  double c=.5*m>a ? log_positive_ratio(A,a) : r<0x1p1020 && a<0x1p1020 ? std::log1p(2*x/((2*a-m)+r))
      : std::log1p(.5*x/((.5*a-.25*m)+.25*r));
  double drift=0; // A-B-m
  // Keep the pole at s=0 at least 1.5 standard deviations away, or 1.5 when
  // the counts are few. That costs a factor exp(1.5^2/2) in the terms.
  const double nearest=1.5/std::sqrt(std::max(1.0,r));
  if(!(c>nearest)) {
    c=nearest;
    A=a*std::exp(c);B=b*std::exp(-c);
    drift=a*std::expm1(c)-b*std::expm1(-c)-x;
  }
  const double variance=A+B;
  const auto part=[](double rate,double tilted,double v) {
    return std::abs(v)<1 ? ((rate*v)*gamma_centered::expm1_remainder_ratio(v))*v : (tilted-rate)-rate*v;
  };
  double exponent=(part(a,A,c)+part(b,B,-c))-c*x,rest=0;
  // One ulp of the exponent is |exponent| ulps of its exponential, so carry a
  // second word. Any c near the saddle serves: take the
  // one whose e^c is A/a (or b/B) for these very doubles, and evaluate
  // (A-a)+(B-b)-m*c there. At larger counts the parts above cancel less, and a
  // rounded rate moves the tail by more than the first word loses.
  const auto ordinary=[](double rate) {return rate==0 || (rate>1e-100 && rate<1e15);};
  if(ordinary(a) && ordinary(b) && ordinary(A) && ordinary(B) && std::abs(m)<1e15) {
    namespace two=two_word;
    const bool first=a>0;
    const two::Number tilt=first ? two::divide({A,0},{a,0}) : two::divide({b,0},{B,0}), shift=two::log(tilt);
    const two::Number other=first ? two::divide({b,0},tilt) : two::Number{0,0};
    const two::Number rates=first ? two::add(two::sum(A,-a),two::add(other,{-b,0})) : two::sum(B,-b);
    const two::Number total=two::add(rates,two::multiply(shift,{-m,0}));
    c=shift.high;exponent=total.high;rest=total.low;
    if(first) {
      B=other.high;
      const two::Number gap=two::add(two::sum(A,-m),two::negative(other));
      drift=gap.high;
    } else drift=-B-m;
  }
  double points=15+9.4*std::sqrt(variance+2.5);
  if(c*variance<points) points=std::max(points,45/c+.5*c*variance);
  points=std::ceil(points);
  const double step=6.283185307179586476925/points;
  const double gap=-std::expm1(-c), shrink=std::exp(-c);
  double sum=.5/gap,size=sum;
  for(double j=1;j<=.5*points;++j) {
    const double t=j*step,half=std::sin(.5*t),sine=std::sin(t),square=2*half*half;
    if(!(variance*square<=45)) break; // also at NaN
    // sin(t)-t, in relative accuracy at small angles.
    const double t2=t*t;
    const double bend=t<.5 ? -t*t2/6*(1-t2/20*(1-t2/42*(1-t2/72*(1-t2/110*(1-t2/156))))) : sine-t;
    const double phase=(A-B)*bend+drift*t;
    const double real=gap+shrink*square,imaginary=shrink*sine;
    double weight=std::exp(-variance*square)/(real*real+imaginary*imaginary);
    if(2*j==points) weight*=.5; // t=pi has no mirror image
    const double first=std::cos(phase)*real,second=std::sin(phase)*imaginary;
    sum+=weight*(first+second);
    size+=weight*(std::abs(first)+std::abs(second));
  }
  const double mean=2*sum/points;
  // The terms hardly cancel at such a c. Refuse rather than trust that.
  if(!(sum>1e-4*size) || std::isnan(exponent)) return {kNaN,kNaN};
  return {std::min(0.0,exponent+(rest+std::log(mean))),std::min(1.0,std::exp(exponent)*(mean+mean*rest))};
}
} }
