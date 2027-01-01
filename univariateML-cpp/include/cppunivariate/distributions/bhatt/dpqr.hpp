#pragma once
#include "../../core/libm.hpp"
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
namespace cppunivariate {
namespace bhatt_detail {
inline double logphi(double z){return -.91893853320467274178-(0.5*z)*z;}
inline double logQ(double z) {
  return special::normal_log_upper(z);
}
inline double logdiff(double a,double b){return special::log_diff_exp(a,b);}
// Preserve the existing fitter helper signatures and rounding. The d/p/q
// tail algorithms above use the double overloads and do not borrow range.
inline CPPUNIV_EXTENDED_REAL logphi_extended(CPPUNIV_EXTENDED_REAL z){return -CPPUNIV_EXTENDED_LITERAL(.91893853320467274178,.91893853320467274178L)-z*z/2;}
inline CPPUNIV_EXTENDED_REAL mills_extended(CPPUNIV_EXTENDED_REAL t) {
  if(t<12)return std::sqrt(std::acos(-CPPUNIV_EXTENDED_LITERAL(1.0,1.0L))/2)*std::exp(t*t/2)*std::erfc(t/std::sqrt(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L)));
  CPPUNIV_EXTENDED_REAL r=0;for(int k=40;k>=1;--k)r=k/(t+r);return 1/(t+r);
}
inline CPPUNIV_EXTENDED_REAL logQ_extended(CPPUNIV_EXTENDED_REAL z) {
  return z>=0?logphi_extended(z)+std::log(mills_extended(z)):std::log1p(-std::erfc(-z/std::sqrt(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L)))/2);
}
inline CPPUNIV_EXTENDED_REAL logdiff_extended(CPPUNIV_EXTENDED_REAL a,CPPUNIV_EXTENDED_REAL b){return a+std::log(-std::expm1(std::min(CPPUNIV_EXTENDED_LITERAL(0.0,0.0L),b-a)));}
inline CPPUNIV_EXTENDED_REAL logH_extended(CPPUNIV_EXTENDED_REAL z) {
  if(z>=12){CPPUNIV_EXTENDED_REAL r=0;for(int k=40;k>=2;--k)r=k/(z+r);const CPPUNIV_EXTENDED_REAL h=1/(z+r);return logphi_extended(z)+std::log(h/(z+h));}
  if(z>=0)return logphi_extended(z)+std::log1p(-z*mills_extended(z));
  return std::log(std::exp(logphi_extended(z))-z*std::exp(logQ_extended(z)));
}
inline bool valid(double m,double s,double a){return std::isfinite(m)&&std::isfinite(s)&&s>0&&std::isfinite(a)&&a>=0;}
// Standardized CDF. With b=a/sigma and H(u)=phi(u)-u*Q(u), the upper tail at
// z>=0 is S(z)=(H(z-b)-H(z+b))/(2b) and the density f=(Q(z-b)-Q(z+b))/(2b).
//
// h(u)=H(u)/phi(u) for u>=0, free of the cancellation in phi-u*Q. Chebyshev
// fit of (1+u)^2*h(u) in t=(u-4)/(u+4), truncated below 2e-17.
inline double reduced_loss(double u) {
  constexpr double c[27]={
    1.334761708643933,-0.3468644384456947,-0.17268170834610128,0.3535472764761269,
    -0.2212615063801503,0.027117664484883328,0.056082893339422395,-0.03889109207047767,
    0.004677620881409152,0.005832613608273525,-0.001935822570159025,-0.0008822522289429368,
    0.00042624294436056405,0.00017449464979044386,-8.088403057279302e-05,-4.350580758452795e-05,
    1.2501180499065316e-05,1.1615003425816803e-05,-7.852199398893984e-07,-2.8938989793514926e-06,
    -4.331407040970601e-07,6.009364051219262e-07,2.1951051635580474e-07,-8.975982734902976e-08,
    -5.250839166159316e-08,7.052601460015465e-09,5.695878543494985e-09};
  const double t=(u-4)/(u+4);
  double value=c[26];
  for (int k=25;k>=0;--k) value=value*t+c[k];
  return value/(1+u)/(1+u);
}
// Q(u)/phi(u) for u>=0, given h(u).
inline double mills_ratio(double u,double h) {
  return u<0.5 ? special::normal_upper(u)*2.5066282746310005024*std::exp((0.5*u)*u) : (1-h)/u;
}
// phi(u+low) for the unevaluated sum u+low, low about an ulp of u.
inline double phi(double u,double low) {
  const double square=u*u;
  if (!(square<1500)) return 0;
  return 0.39894228040143267794*std::exp(-0.5*square)*(1-0.5*libm::fma(u,u,-square)-u*low);
}
// Hermite expansion in the smaller of location x and half-width h, used for
// h*(1+x)<=1. With g_k=He_{2k-1}(x)*h^(2k-2)/(x*(2k+1)!) and k>=1, a, b and c
// sum g_k with weights 1, 2k+1 and 2k*(2k+1); e sums He_{2k}(x)*h^(2k)/(2k+1)!.
struct HermiteSums { double a, b, c, e; };
inline HermiteSums hermite_sums(double x,double h) {
  const double y=x*h, y2=y*y, h2=h*h;
  double g=1.0/6, e=(y2-h2)/6;
  HermiteSums s{0,0,0,0};
  for (int k=1;k<=20;++k) {
    const double m=2*k;
    s.a+=g;s.b+=(m+1)*g;s.c+=m*(m+1)*g;s.e+=e;
    if (std::abs(g)<1e-18 && std::abs(e)<1e-18) break;
    const double scale=1/((m+2)*(m+3)), next=(e-m*h2*g)*scale;
    e=y2*next-(m+1)*h2*e*scale;
    g=next;
  }
  return s;
}
// A tail, its logarithm, the hazard f/S and the logarithmic slope f'/f.
struct Tail { double value, log_value, hazard, slope; };
// Tail phi(u+low)*reduced/divisor; log_divisor serves the abnormal range.
inline Tail scaled_tail(double u,double low,double reduced,double divisor,
                        double log_divisor,double hazard,double slope) {
  const double value=phi(u,low)*reduced/divisor;
  if (std::isnormal(value)) return {value,std::log(value),hazard,slope};
  const double lp=logphi(u)+std::log(reduced)-log_divisor;
  return {std::exp(lp),lp,hazard,slope};
}
// H(u+low)-H(u+low+2b) with 2*b*z=gap, over divisor (2b, or 1 for the edge).
inline Tail loss_tail(double u,double low,double hi,double gap,double divisor,double log_divisor) {
  if (u>=0) {
    const double h=reduced_loss(u), m=mills_ratio(u,h);
    if (gap>45) return scaled_tail(u,low,h,divisor,log_divisor,m/h,-1/m);
    const double fade=std::exp(-gap), h2=reduced_loss(hi);
    const double reduced=h-fade*h2, density=m-fade*mills_ratio(hi,h2);
    return scaled_tail(u,low,reduced,divisor,log_divisor,density/reduced,(fade-1)/density);
  }
  const double v=-u, h=reduced_loss(v), near=phi(v,-low);
  double value=v+(near*h-low), density=1-near*mills_ratio(v,h), slope=-near;
  if (hi<9) {
    const double far=phi(hi,0), h2=reduced_loss(hi);
    value-=far*h2;density-=far*mills_ratio(hi,h2);slope+=far;
  }
  const double tail=value/divisor;
  return {tail,std::isnormal(tail)?std::log(tail):std::log(value)-log_divisor,density/value,slope/density};
}
// S(z) for z=|x-mu|/sigma, with z-b=lo+lo_low and z itself carrying z_low.
inline Tail upper_tail(double z,double z_low,double lo,double lo_low,double b,double log_divisor) {
  if (lo==special::kPosInf) return {0,special::kNegInf,special::kPosInf,special::kNegInf};
  if (b*(1+z)>1) return loss_tail(lo,lo_low,z+b,2*b*z,2*b,log_divisor);
  const auto s=hermite_sums(z,b);
  const double y=b*z, extra=(y*b)*s.a, density=1+s.e;
  const double slope=-z*std::exp(-0.5*b*b)*(1+y*y/6*(1+y*y/20))/density;
  if (z<0.5) {
    const double near=phi(z,z_low), value=special::normal_upper(z)+near*(extra-z_low);
    return {value,std::log(value),near*density/value,slope};
  }
  const double reduced=mills_ratio(z,reduced_loss(z))+extra;
  return scaled_tail(z,z_low,reduced,1,0,density/reduced,slope);
}
// The distance of x to mu and to the nearer edge as unevaluated sums. In the
// uniform part the normal tail is below 1e-20 of the uniform one.
struct Position { double d, d_low, edge, edge_low; bool left, uniform; };
inline Position locate(double x,double mu,double sigma,double a) {
  const double signed_d=x-mu, sign=signed_d<0?-1.0:1.0, d=std::abs(signed_d);
  const double d_low=sign*special::addition_residual(x,-mu,signed_d);
  const double raw=d-a, raw_low=special::addition_residual(d,-a,raw)+d_low;
  const double edge=raw+raw_low;
  return {d,d_low,edge,(raw-edge)+raw_low,signed_d<=0,edge/sigma<-9};
}
inline Tail located_tail(const Position &p,double sigma,double a) {
  const double lo=p.edge/sigma, z=p.d/sigma;
  const double lo_low=std::isfinite(lo)?(libm::fma(-lo,sigma,p.edge)+p.edge_low)/sigma:0;
  const double z_low=std::isfinite(z)?(libm::fma(-z,sigma,p.d)+p.d_low)/sigma:0;
  const double log_divisor=a>0?std::log(2.0)+std::log(a)-std::log(sigma):0;
  return upper_tail(z,z_low,lo,lo_low,a/sigma,log_divisor);
}
// Root of a decreasing log-concave tail. Halley steps on its logarithm are
// cubic, so the step from a log residual below 1e-5 is the last. The bracket
// guards the start; the step test covers residuals dominated by rounding.
template <typename Evaluate>
inline double tail_root(Evaluate evaluate,double x,double lo,double hi,double target,double log_target) {
  for (int k=0;k<200;++k) {
    const Tail t=evaluate(x);
    const double r=std::isnormal(t.value) && std::isnormal(target) ?
        std::log(t.value/target) : t.log_value-log_target;
    if (r>0) lo=x; else hi=x;
    const double step=r/t.hazard/std::max(0.5,1+0.5*r*(1+t.slope/t.hazard));
    double next=x+step;
    if (!(next>=lo && next<=hi)) next=lo+(hi-lo)/2;
    const bool last=std::abs(r)<=1e-5 || std::abs(next-x)<=1e-9*std::abs(next);
    x=next;
    if (last) break;
  }
  return x;
}
// z with S(0)-S(z)=offset, for offset in (0,1/4] and b<18. The center is
// expanded directly, so z keeps its relative accuracy down to the median.
inline double central_root(double offset,double b) {
  const double f0=b<1e-8 ? 0.39894228040143267794 : std::erf(b*0.70710678118654752440)/(2*b);
  const double edge=phi(b,0);
  double z=offset/f0;
  for (int k=0;k<50;++k) {
    double g,f,df;
    if (z*(1+b)<=1) {
      const auto s=hermite_sums(b,z);
      const double z2=z*z;
      g=z*(f0-edge*z2*s.a);f=f0-edge*z2*s.b;df=-edge*z*s.c;
    } else if (z<b) {
      const double u=b-z, v=b+z, hu=reduced_loss(u), hv=reduced_loss(v), near=phi(u,0), far=phi(v,0);
      g=(z-(near*hu-far*hv))/(2*b);
      f=(1-near*mills_ratio(u,hu)-far*mills_ratio(v,hv))/(2*b);
      df=(far-near)/(2*b);
    } else {
      const double lo=z-b;
      const Tail t=upper_tail(z,0,lo,special::addition_residual(z,-b,lo),b,0);
      g=0.5-t.value;f=t.value*t.hazard;df=t.slope*f;
    }
    const double r=offset-g, step=r/f/std::max(0.5,1+0.5*r*df/(f*f));
    z=std::max(z*0.5,z+step);
    if (std::abs(step)<=1e-6*z) break;
  }
  return z;
}

}
namespace distributions {
inline double dbhatt(double x,double mu=0,double sigma=1,double a=1,bool log=false) {
  if(!bhatt_detail::valid(mu,sigma,a)||std::isnan(x))return special::kNaN;
  if(!std::isfinite(x))return log?special::kNegInf:0;
  double l;
  if(!std::isfinite(x-mu)) {
    l=dbhatt(x/4,mu/4,std::max(sigma/4,std::numeric_limits<double>::denorm_min()),a/4,true)-2*0.69314718055994530942;
    return log?l:std::exp(l);
  }
  // The hazard times the tail that the CDF reports, so the two agree where the
  // rounding of x-mu decides the side of an edge.
  const auto position=bhatt_detail::locate(x,mu,sigma,a);
  if (position.uniform) l=-std::log(2.0)-std::log(a);
  else {
    const auto t=bhatt_detail::located_tail(position,sigma,a);
    l=t.log_value==special::kNegInf ? special::kNegInf : t.log_value+std::log(t.hazard)-std::log(sigma);
  }
  return log?l:std::exp(l);
}
inline double pbhatt(double q,double mu=0,double sigma=1,double a=1,bool lower_tail=true,bool log_p=false) {
  if(!bhatt_detail::valid(mu,sigma,a)||std::isnan(q))return special::kNaN;
  if(!std::isfinite(q)){const bool one=lower_tail?q>0:q<0;return log_p?(one?0:special::kNegInf):(one?1:0);}
  if(!std::isfinite(q-mu))
    return pbhatt(q/4,mu/4,std::max(sigma/4,std::numeric_limits<double>::denorm_min()),a/4,lower_tail,log_p);
  const auto position=bhatt_detail::locate(q,mu,sigma,a);
  double small,log_small;
  if (position.uniform) {
    small=0.5*(-position.edge/a);
    log_small=std::isnormal(small)?std::log(small):std::log(-position.edge)-std::log(a)-std::log(2.0);
  } else {
    const auto t=bhatt_detail::located_tail(position,sigma,a);
    small=t.value;log_small=t.log_value;
  }
  if (std::isnormal(small)) return special::small_tail_probability(small,position.left,lower_tail,log_p);
  return special::tail_probability(special::tails_from_log(log_small,position.left),lower_tail,log_p);
}
inline double qbhatt(double p,double mu=0,double sigma=1,double a=1,bool lower_tail=true,bool log_p=false) {
  if(!bhatt_detail::valid(mu,sigma,a)||std::isnan(p)||(log_p?p>0:p<0||p>1))return special::kNaN;
  const double offset=special::probability_offset(p,log_p)*(lower_tail?1.0:-1.0);
  if (offset==0) return mu;
  const bool left=offset<0;
  const double sign=left?-1.0:1.0, b=a/sigma;
  const double small=special::smaller_probability(p,left,lower_tail,log_p);
  const double log_small=log_p && left==lower_tail ? p : std::log(small);
  if (log_small==special::kNegInf) return sign*special::kPosInf;
  if (b>=18) {
    // Only the nearer edge matters: H(u)=2*b*small at x=mu+-(a+sigma*u).
    double target=2*small*b, log_target=std::log(target);
    if (!std::isnormal(small) || !std::isnormal(target)) {
      log_target=log_small+std::log(2.0)+std::log(a)-std::log(sigma);
      target=std::exp(log_target);
    }
    // Displacements from the edge mu+-a, which itself may round or cancel.
    const double center=mu+sign*a, low=special::addition_residual(mu,sign*a,center);
    if (target>=9) return small<0.25 && std::isfinite(center) ? center+libm::fma(-sign*(2*small),a,low)
                                                             : libm::fma(2*offset,a,mu);
    const auto evaluate=[](double u) {
      return bhatt_detail::loss_tail(u,0,special::kPosInf,special::kPosInf,1,0);
    };
    double u;
    if (target>=0.3989) u=bhatt_detail::tail_root(evaluate,-target,-target,1,target,log_target);
    else {
      const double excess=-0.9189-log_target, bound=std::sqrt(2.0)*std::sqrt(excess);
      const double start=std::sqrt(2.0)*std::sqrt(std::max(0.0,excess-std::log1p(bound+excess)));
      u=bhatt_detail::tail_root(evaluate,start,0,bound+1e-3,target,log_target);
    }
    const double x=center+libm::fma(sign*sigma,u,low);
    return std::isfinite(x) ? x : 2*libm::fma(sign,libm::fma(sigma/2,u,a/2),mu/2);
  }
  double z;
  if (std::abs(offset)<=0.25) z=bhatt_detail::central_root(std::abs(offset),b);
  else {
    // Q(z-b) and the sub-Gaussian bound with variance 1+b^2/3 both exceed S.
    const double bound=std::min(b+std::sqrt(2.0)*std::sqrt(-log_small-0.6931471805599453),
                                std::sqrt(2*(1+b*b/3))*std::sqrt(-log_small));
    const double b_low=std::isfinite(b)?libm::fma(-b,sigma,a)/sigma:0;
    z=bhatt_detail::tail_root([&](double x) {
      const double lo=x-b;
      return bhatt_detail::upper_tail(x,0,lo,special::addition_residual(x,-b,lo)-b_low,b,
                                      b>0?std::log(2*b):0);
    },bound,0,bound*1.000001,small,log_small);
  }
  return libm::fma(sign*sigma,z,mu);
}
template <typename Rng> inline double rbhatt(Rng& rng,double mu=0,double sigma=1,double a=1){if(!bhatt_detail::valid(mu,sigma,a))return special::kNaN;return mu+sigma*rng.rnorm()+rng.runif(-a,a);}
}
}
