#pragma once
#include "../../core/libm.hpp"
#include "../gamma/dpqr.hpp"
#include "../../special/count_tails.hpp"
#include "../../special/special.hpp"
#include "../../special/tails.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
namespace cppunivariate { namespace distributions {
// Boost's log-CDF seam may underflow in the lower tail before taking logs.
// The positive incomplete-gamma series restores that logarithm directly.
inline double dgamma_logtail(double t,double shape,bool lower) {
  const double value=pgamma(t,shape,1,lower,true);
  if (!lower || std::isfinite(value) || !(t>0) || !std::isfinite(t)) return value;
  double sum=1,term=1;
  for (int j=1;j<=100000;++j) {
    term*=t/(shape+j); sum+=term;
    if (term<2e-16*sum) return shape*std::log(t)-t-special::lgamma(shape+1)+std::log(sum);
  }
  return value;
}
// Integrate a centered Taylor series over one physical cell. On |z|=2,
// |f(mid+z)/f(mid)| <= exp(2|s|+(shape-1)*(2/mid)^2/(2*(1-2/mid))).
// Cauchy's coefficient bound controls the omitted terms after degree 32.
inline bool dgamma_centered_cell(double x,double shape,double rate,double &lp) {
  if(!(shape>=16 && x>4 && x<4503599627370496.0)) return false;
  const double mid=x+.5, displacement=libm::fma(mid,rate,-shape);
  const double u=displacement/shape;
  if(std::abs(u)>.5) return false;
  const double slope=-(displacement+1)/mid, r=2/mid;
  const double log_bound=2*std::abs(slope)+(shape-1)*r*r/(2*(1-r));
  if(log_bound>10) return false;
  double previous=1,current=.5*slope,sum=1;
  for(int n=1;n<32;++n) {
    const double next=((.5*slope-.5*n/mid)*current-(.25*rate/mid)*previous)/(n+1);
    if((n+1)%2==0) sum+=next/(n+2);
    previous=current;current=next;
  }
  const double remainder=std::exp(log_bound)*libm::pow(.25,33)/.75;
  if(!(sum>0 && remainder<=1e-13*sum)) return false;
  lp=.5*std::log(shape)-std::log(mid)-.91893853320467274178
    -special::density_stirling_remainder(shape)-special::scaled_positive_deviance(shape,u)+std::log(sum);
  return true;
}
// x*rate, or (x+1)*rate with next, as t+low, and t+low-shape: rounding the
// product alone moves the log tail by about shape*u*2^-53 at displacement u.
struct DgammaPoint {
  double t,displacement;
};
inline DgammaPoint dgamma_point(double x,double shape,double rate,bool next) {
  const double t=x*rate;
  if(!std::isfinite(t)) return {t,t};
  const double low=libm::fma(x,rate,-t);
  return {t+(next?low+rate:low),(t-shape)+(next?low+rate:low)};
}
// shape*(u-log(t/shape)) for u=displacement/shape.
inline double dgamma_penalty(const DgammaPoint &at,double shape) {
  const double u=at.displacement/shape;
  return u>-.5 ? special::scaled_positive_deviance(shape,u) : shape*(u-(std::log(at.t)-std::log(shape)));
}
// Log tail of the unit-rate gamma law. The routes and bounds for shape>=16 are
// those of gamma_laplace_tails and gamma_centered_physical_tails.
inline double dgamma_tail(const DgammaPoint &at,double shape,bool lower) {
  if(shape<16 || !(at.t>0) || !std::isfinite(at.t)) return dgamma_logtail(at.t,shape,lower);
  const double beyond=at.displacement+1;
  special::LogTails tails;
  if(beyond!=0 && std::log(4.0)+std::log(shape-1)-2*std::log(std::abs(beyond))<std::log(5e-13))
    tails=special::tails_from_log(.5*std::log(shape)-.91893853320467274178
      -special::density_stirling_remainder(shape)-dgamma_penalty(at,shape)-std::log(std::abs(beyond)),beyond<0);
  else {
    const double u=at.displacement/shape, root=std::sqrt(shape);
    const double w=root*(u>-.5 ? std::log1p(u) : std::log(at.t)-std::log(shape));
    tails=special::tails_from_log(special::gamma_centered::log_tail(w,1/root),w<0);
  }
  return special::tail_probability(tails,lower,true);
}
// log P(x<=Y<x+1) where the log density bends by at most one over the cell.
// With s=(shape-1)/x-rate, f(x+z)/f(x)=exp(s*z-(shape-1)*(z/x-log1p(z/x))),
// and s comes from the two-word displacement.
inline bool dgamma_smooth_cell(double x,double shape,double rate,double &lp) {
  if(!(x>=8 && std::abs(shape-1)/x<=x)) return false;
  const auto at=dgamma_point(x,shape,rate,false);
  const double slope=-(at.displacement+1)/x;
  if(!(std::abs(slope)<=5)) return false;
  const double cell=special::count_tails::gauss16([&](double z) {
    return std::exp(slope*z-special::scaled_positive_deviance(shape-1,z/x));
  },0,1);
  const double at_x=shape>=16
    ? .5*std::log(shape)-.91893853320467274178-special::density_stirling_remainder(shape)-dgamma_penalty(at,shape)
    : shape*(std::log(x)+std::log(rate))-at.t-special::lgamma(shape);
  lp=at_x-std::log(x)+std::log(cell);
  return true;
}
inline double ddgamma(double x, double shape, double rate, bool log = false) {
  if (!(shape > 0 && rate > 0) || !std::isfinite(shape) || !std::isfinite(rate) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  double lp = -std::numeric_limits<double>::infinity();
  if (std::isfinite(x) && x >= 0 && x == std::floor(x)) {
    const auto a=dgamma_point(x,shape,rate,false), b=dgamma_point(x,shape,rate,true);
    if (dgamma_centered_cell(x,shape,rate,lp) || dgamma_smooth_cell(x,shape,rate,lp)) {}
    else if (x == 0) lp=dgamma_tail(b,shape,true);
    else if (rate*(1+std::abs((shape-1)/a.t-1)) < 1e-6) {
      // Narrow intervals can lose their endpoint difference. Midpoint expansion.
      lp=special::dgamma((x+0.5)*rate,shape,1,true)+std::log(rate);
    } else {
      const bool lower = special::fs_gamma_p(a.t,shape,true,false) < 0.5;
      const double hi=dgamma_tail(lower ? b : a,shape,lower);
      if(hi==lp) return log ? lp : 0;
      double gap=dgamma_tail(lower ? a : b,shape,lower)-hi;
      // Where the log density falls or rises by over 5 per unit the tails differ
      // by far more than this; only huge logs can lose that difference.
      if(x>=8 && std::abs(a.displacement+1)>5*x) gap=std::min(gap,-.25);
      lp=hi+special::fs_log1mexp(gap);
    }
  }
  return log ? lp : std::exp(lp);
}
inline double pdgamma(double q,double shape,double rate,bool lower_tail=true,bool log_p=false) {
  if (!(shape>0 && rate>0) || !std::isfinite(shape) || !std::isfinite(rate) || std::isnan(q))
    return std::numeric_limits<double>::quiet_NaN();
  if (q<0) return lower_tail ? (log_p ? -std::numeric_limits<double>::infinity() : 0) : (log_p ? 0 : 1);
  if (std::isinf(q)) return lower_tail ? (log_p ? 0 : 1) : (log_p ? -std::numeric_limits<double>::infinity() : 0);
  const double lp=dgamma_tail(dgamma_point(std::floor(q),shape,rate,true),shape,lower_tail);
  return log_p ? lp:std::exp(lp);
}
inline double qdgamma(double p,double shape,double rate,bool lower_tail=true,bool log_p=false) {
  const double lp=log_p ? p : std::log(p);
  if (std::isnan(lp) || lp>0 || (!log_p && p<0) || !(shape>0 && rate>0) || !std::isfinite(shape) || !std::isfinite(rate))
    return std::numeric_limits<double>::quiet_NaN();
  if (lp==-INFINITY) return lower_tail ? 0 : INFINITY;
  if (lp==0) return lower_tail ? INFINITY : 0;
  const double z=special::fs_gamma_q(lp,shape,lower_tail)/rate;
  const auto search=[&]() {
    return special::discrete_search(0,INFINITY,[&](double k) {
      const double f=pdgamma(k,shape,rate,lower_tail,log_p);
      return special::discrete_reached(f,p,lower_tail,log_p);
    });
  };
  const auto nearest=[&](double found) {
    return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pdgamma(x,shape,rate,lower_tail,log_p);});
  };
  if (!std::isfinite(z) || std::abs(z)>=9007199254740992.0) return nearest(search());
  double q=std::max(0.0,std::ceil(z)-1);
  const auto hit=[&](double x) {
    return special::discrete_reached(pdgamma(x,shape,rate,lower_tail,log_p),p,lower_tail,log_p);
  };
  for(int i=0;i<2 && hit(q)==0;++i) q+=1;
  for(int i=0;i<2 && q>0 && hit(q-1)==1;++i) q-=1;
  if(hit(q)<0 || hit(q-1)<0) return std::numeric_limits<double>::quiet_NaN();
  if(q-1==q || hit(q)!=1 || hit(q-1)!=0) return nearest(search());
  return nearest(q);
}
template <typename Rng> inline double rdgamma(Rng &rng,double shape,double rate) {
  if (!(shape>0 && rate>0) || !std::isfinite(shape) || !std::isfinite(rate)) return std::numeric_limits<double>::quiet_NaN();
  return std::floor(rng.rgamma(shape,1/rate));
}
}}
