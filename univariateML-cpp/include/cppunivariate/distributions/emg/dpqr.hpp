#pragma once
#include "../../core/libm.hpp"
#include "../../special/tails.hpp"
#include "../../special/normal_mills.hpp"
#include "../../core/precision.hpp"
#include "../../special/constants.hpp"
#include <algorithm>
#include <cmath>
#include <limits>

namespace cppunivariate {
namespace emg_detail {
inline bool valid(double mu,double sigma,double lambda) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma>0 && std::isfinite(lambda) && lambda>0;
}
// Normal Mills ratio M(t)=Phi(-t)/phi(t). Laplace's continued fraction
// avoids the exp(t*t/2)*erfc(t/sqrt(2)) overflow/underflow pair.
inline CPPUNIV_EXTENDED_REAL mills(CPPUNIV_EXTENDED_REAL t) {
  if(t<12) return std::sqrt(std::acos(-CPPUNIV_EXTENDED_LITERAL(1.0,1.0L))/2)*std::exp(t*t/2)*std::erfc(t/std::sqrt(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L)));
  CPPUNIV_EXTENDED_REAL r=0;
  for(int k=40;k>=1;--k) r=k/(t+r);
  return 1/(t+r);
}
inline CPPUNIV_EXTENDED_REAL logmills(CPPUNIV_EXTENDED_REAL t) {
  if(t>=0) return std::log(mills(t));
  return t*t/2+std::log(std::sqrt(std::acos(-CPPUNIV_EXTENDED_LITERAL(1.0,1.0L))/2)*std::erfc(t/std::sqrt(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L))));
}
inline CPPUNIV_EXTENDED_REAL logphi(CPPUNIV_EXTENDED_REAL z) { return -z*z/2-CPPUNIV_EXTENDED_LITERAL(0.918938533204672741780329736406,0.918938533204672741780329736406L); }
inline CPPUNIV_EXTENDED_REAL logPhi(CPPUNIV_EXTENDED_REAL z) {
  if(z<=0) return logphi(z)+logmills(-z);
  return std::log1p(-std::erfc(z/std::sqrt(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L)))/2);
}
inline CPPUNIV_EXTENDED_REAL log1mexp(CPPUNIV_EXTENDED_REAL x) {
  return x< -CPPUNIV_EXTENDED_LITERAL(0.693147180559945309417232121458,0.693147180559945309417232121458L) ? std::log1p(-std::exp(x)) : std::log(-std::expm1(x));
}
inline CPPUNIV_EXTENDED_REAL logadd(CPPUNIV_EXTENDED_REAL a,CPPUNIV_EXTENDED_REAL b) {
  return std::max(a,b)+std::log1p(std::exp(-std::abs(a-b)));
}
inline CPPUNIV_EXTENDED_REAL logterm(CPPUNIV_EXTENDED_REAL z,CPPUNIV_EXTENDED_REAL a) {
  const CPPUNIV_EXTENDED_REAL t=a-z;
  return t>=0 ? logphi(z)+logmills(t) : a*(a/2-z)+logPhi(-t);
}
// -M'(t)=1-t*M(t), evaluated without subtracting nearly equal numbers.
inline CPPUNIV_EXTENDED_REAL dmills(CPPUNIV_EXTENDED_REAL t) {
  if(t<12) return 1-t*mills(t);
  CPPUNIV_EXTENDED_REAL r=0;
  for(int k=40;k>=2;--k) r=k/(t+r);
  const CPPUNIV_EXTENDED_REAL h=1/(t+r);
  return h/(t+h);
}
inline CPPUNIV_EXTENDED_REAL lowerlog(CPPUNIV_EXTENDED_REAL z,CPPUNIV_EXTENDED_REAL a) {
  // For small a the difference M(-z)-M(a-z) cancels. Integrate -M'
  // over the short interval by an eight-point Gauss-Legendre rule.
  const CPPUNIV_EXTENDED_REAL t=-z;
  if((t>=0 ? a/std::max(CPPUNIV_EXTENDED_LITERAL(1.0,1.0L),t) : a*std::max(CPPUNIV_EXTENDED_LITERAL(1.0,1.0L),-t))<CPPUNIV_EXTENDED_LITERAL(0.01,0.01L)) {
    constexpr CPPUNIV_EXTENDED_REAL nodes[4]={CPPUNIV_EXTENDED_LITERAL(.18343464249564980494,.18343464249564980494L),CPPUNIV_EXTENDED_LITERAL(.52553240991632898582,.52553240991632898582L),CPPUNIV_EXTENDED_LITERAL(.79666647741362673959,.79666647741362673959L),CPPUNIV_EXTENDED_LITERAL(.96028985649753623168,.96028985649753623168L)};
    constexpr CPPUNIV_EXTENDED_REAL weights[4]={CPPUNIV_EXTENDED_LITERAL(.36268378337836198297,.36268378337836198297L),CPPUNIV_EXTENDED_LITERAL(.31370664587788728734,.31370664587788728734L),CPPUNIV_EXTENDED_LITERAL(.22238103445337447054,.22238103445337447054L),CPPUNIV_EXTENDED_LITERAL(.10122853629037625915,.10122853629037625915L)};
    auto logderivative=[&](CPPUNIV_EXTENDED_REAL u) {
      const CPPUNIV_EXTENDED_REAL au=a*u,b=z-au;
      // phi(z)*(-M'(-z+au)); this form also avoids exp(z*z/2)
      // for very large positive z and rates far below machine epsilon.
      if(b>0) return logadd(logphi(z),std::log(b)+au*(au/2-z)+logPhi(b));
      return logphi(z)+std::log(dmills(-b));
    };
    CPPUNIV_EXTENDED_REAL s=-std::numeric_limits<CPPUNIV_EXTENDED_REAL>::infinity();
    for(int k=0;k<4;++k) {
      const CPPUNIV_EXTENDED_REAL pair=logadd(logderivative((1-nodes[k])/2),logderivative((1+nodes[k])/2));
      s=logadd(s,std::log(weights[k])+pair);
    }
    return std::log(a)+s-std::log(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L));
  }
  if(z<=0) return logPhi(z)+log1mexp(logmills(a-z)-logmills(-z));
  const CPPUNIV_EXTENDED_REAL l=logPhi(z), b=logterm(z,a);
  return l+log1mexp(std::min(CPPUNIV_EXTENDED_LITERAL(0.0,0.0L),b-l));
}
// The smaller tail in z=(x-mu)/sigma, a=lambda*sigma, on natural scales:
// value (zero if it underflows), its logarithm, and tail over density.
struct Tail { double value,log,ratio; };
inline Tail lower_tail(double z,double a) {
  if (z<=1) {
    // phi(z)*(M(-z)-M(a-z)).
    const double mass=special::normal_mills_difference(-z,a);
    const double square=z*z,low=libm::fma(z,z,-square),e=std::exp(-0.5*square);
    const double value=0.39894228040143267794*mass*libm::fma(e,-0.5*low,e);
    return {std::isnormal(e) && std::isnormal(value)?value:0,
        (std::log(mass)-0.91893853320467274178)-(0.5*z)*z,mass/(a*special::normal_mills(a-z))};
  }
  // The normal term is nearly one here, so integrate over the exponential
  // displacement z+d instead of subtracting. The peak at d=0 has unit width.
  double value=0;
  const double from=-std::min(z,9.0),width=(9-from)/12;
  for (int i=0;i<12;++i) value-=special::gauss10([&](double d) {
    return std::exp(-0.5*d*d)*std::expm1(-a*(z+d)); },from+i*width,from+(i+1)*width);
  value*=0.39894228040143267794;
  const double density=a*std::exp(-a*(z-a/2))*(z>a?1-special::normal_upper(std::min(z-a,37.0))
                                                  :special::normal_upper(std::min(a-z,37.0)));
  return {value,std::log(value),value/density};
}
inline Tail upper_tail(double z,double a) {
  if (z>a) {
    // exp(-a*(z-a/2))*(Phi(z-a)+phi(z-a)*M(z)).
    const double d=z-a,below=1-special::normal_upper(std::min(d,37.0));
    const double mass=below+0.39894228040143267794*std::exp(-0.5*d*d)*special::normal_mills(z);
    const double v=z-a/2,h=a*v,e=std::exp(-h),value=mass*libm::fma(e,-libm::fma(a,v,-h),e);
    return {std::isnormal(e) && std::isnormal(value)?value:0,std::log(mass)-h,mass/(a*below)};
  }
  // phi(z)*(M(z)+M(a-z)).
  const double shifted=special::normal_mills(a-z),mass=special::normal_mills(z)+shifted;
  const double square=z*z,low=libm::fma(z,z,-square),e=std::exp(-0.5*square);
  const double value=0.39894228040143267794*mass*libm::fma(e,-0.5*low,e);
  return {std::isnormal(e) && std::isnormal(value)?value:0,
      (std::log(mass)-0.91893853320467274178)-(0.5*z)*z,mass/(a*shifted)};
}
}
namespace distributions {
inline double demg(double x,double mu,double sigma,double lambda,bool log=false) {
  if(!emg_detail::valid(mu,sigma,lambda) || std::isnan(x)) return special::kNaN;
  if(!std::isfinite(x)) return log ? special::kNegInf : 0;
  const CPPUNIV_EXTENDED_REAL z=(static_cast<CPPUNIV_EXTENDED_REAL>(x)-mu)/sigma,a=static_cast<CPPUNIV_EXTENDED_REAL>(lambda)*sigma;
  const double l=static_cast<double>(std::log(static_cast<CPPUNIV_EXTENDED_REAL>(lambda))+emg_detail::logterm(z,a));
  return log ? l : std::exp(l);
}
inline double pemg(double q,double mu,double sigma,double lambda,bool lower_tail=true,bool log_p=false) {
  if(!emg_detail::valid(mu,sigma,lambda) || std::isnan(q)) return special::kNaN;
  if(!std::isfinite(q)) { const bool one=lower_tail ? q>0 : q<0; return log_p ? (one?0:special::kNegInf) : (one?1:0); }
  const CPPUNIV_EXTENDED_REAL z=(static_cast<CPPUNIV_EXTENDED_REAL>(q)-mu)/sigma,a=static_cast<CPPUNIV_EXTENDED_REAL>(lambda)*sigma;
  const CPPUNIV_EXTENDED_REAL l=emg_detail::lowerlog(z,a);
  const CPPUNIV_EXTENDED_REAL u=emg_detail::logadd(emg_detail::logPhi(-z),emg_detail::logterm(z,a));
  const CPPUNIV_EXTENDED_REAL own=lower_tail?l:u, other=lower_tail?u:l;
  const double ans=static_cast<double>(std::min(CPPUNIV_EXTENDED_LITERAL(0.0,0.0L),own<other?own:emg_detail::log1mexp(other)));
  return log_p?ans:std::exp(ans);
}
inline double qemg(double p,double mu,double sigma,double lambda,bool lower_tail=true,bool log_p=false) {
  if(!emg_detail::valid(mu,sigma,lambda) || std::isnan(p) || (log_p?p>0:p<0||p>1)) return special::kNaN;
  if(p==(log_p?special::kNegInf:0)) return lower_tail?special::kNegInf:special::kPosInf;
  if(p==(log_p?0:1)) return lower_tail?special::kPosInf:special::kNegInf;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  const bool left=tails.lower<tails.upper;
  const double a=lambda*sigma,small=std::min(tails.lower,tails.upper);
  const double goal=special::smaller_probability(p,left,lower_tail,log_p);
  // Both log tails are concave in z because the density is log concave, so
  // Newton is monotone after at most one step.
  const double normal=special::normal_upper_start(small),waiting=-small/a+a/2;
  // Taylor about the zero-mean exponential displacement. E delta=0,
  // E delta^2=t^2, E |delta|^3<=16t^3; the central density is >.23/sigma.
  // This keeps relative accuracy near z=0, where the tails lose it.
  double candidate=special::kNaN,candidate_error=special::kPosInf;
  const double exponential_mean=1/lambda,relative=exponential_mean/sigma;
  if (relative<=.001 && std::isfinite(exponential_mean) && normal<=.02) {
    const double central=special::normal_quantile(p,lower_tail,log_p),center=mu+exponential_mean;
    if (std::abs(central)<=.01) {
      candidate=libm::fma(sigma,central,center)+special::addition_residual(mu,exponential_mean,center);
      candidate_error=8*(sigma*relative)*relative*(std::abs(central)+relative);
    }
  }
  if (std::isfinite(candidate) && candidate_error<=2e-16*std::max(sigma,std::abs(candidate))) return candidate;
  double z=left?(a<1?std::max(-normal,goal/a):-normal):waiting>a?waiting:normal;
  if (std::isnormal(a) && std::isfinite(a*a)) for (int k=0;k<200;++k) {
    const auto tail=left?emg_detail::lower_tail(z,a):emg_detail::upper_tail(z,a);
    const double error=tail.value>0 && std::isnormal(goal)
        ? special::log_positive_ratio(tail.value,goal) : tail.log-small;
    const double step=left?-error*tail.ratio:error*tail.ratio;
    if (!std::isfinite(step)) break;
    // The slope 1/ratio of the log tail bounds its curvature up to |z|, so
    // the next step is about error^2*ratio, against z and unit scale.
    if (error*error<=1e-17*std::max(1.0,std::abs(z)/tail.ratio) || std::abs(step)<=4e-16*std::abs(z))
      return special::location_scale_sum(mu,sigma,z,step);
    z+=step;
    if (!left) z=std::max(z,0.0);
  }
  if (std::isfinite(candidate) && candidate_error<=1e-11*std::abs(candidate)) return candidate;
  // Extreme scales leave the natural range: solve on x with log tails.
  double target=log_p?p:std::log(p);
  // Always invert the smaller tail, including when p was supplied near one.
  if(target> -0.6931471805599453) {target=std::log(-std::expm1(target));lower_tail=!lower_tail;}
  const double largest=std::numeric_limits<double>::max();
  auto endpoint=[&](CPPUNIV_EXTENDED_REAL v) {return static_cast<double>(std::max(-static_cast<CPPUNIV_EXTENDED_REAL>(largest),std::min(static_cast<CPPUNIV_EXTENDED_REAL>(largest),v)));};
  CPPUNIV_EXTENDED_REAL step=sigma;
  double lo=endpoint(static_cast<CPPUNIV_EXTENDED_REAL>(mu)-step),hi=endpoint(static_cast<CPPUNIV_EXTENDED_REAL>(mu)+step);
  for(int k=0;k<4096 && (lower_tail?pemg(lo,mu,sigma,lambda,true,true)>target:pemg(lo,mu,sigma,lambda,false,true)<target);++k) {
    if(lo== -largest) return special::kNegInf;
    step*=2;lo=endpoint(static_cast<CPPUNIV_EXTENDED_REAL>(mu)-step);
  }
  step=sigma;
  for(int k=0;k<4096 && (lower_tail?pemg(hi,mu,sigma,lambda,true,true)<target:pemg(hi,mu,sigma,lambda,false,true)>target);++k) {
    if(hi==largest) return special::kPosInf;
    step*=2;hi=endpoint(static_cast<CPPUNIV_EXTENDED_REAL>(mu)+step);
  }
  double x=lo/2+hi/2;
  for(int k=0;k<200;++k) {
    const double v=pemg(x,mu,sigma,lambda,lower_tail,true);
    if(lower_tail?v<target:v>target) lo=x; else hi=x;
    if(static_cast<CPPUNIV_EXTENDED_REAL>(hi)-lo<CPPUNIV_EXTENDED_LITERAL(2e-14,2e-14L)*std::max(static_cast<CPPUNIV_EXTENDED_REAL>(sigma),std::abs(static_cast<CPPUNIV_EXTENDED_REAL>(x)-mu))) break;
    const double deriv=std::exp(demg(x,mu,sigma,lambda,true)-v)*(lower_tail?1:-1);
    double next=x-(v-target)/deriv;
    if(!std::isfinite(next) || next<=lo || next>=hi) next=lo/2+hi/2;
    x=next;
  }
  return lo/2+hi/2;
}
template <typename Rng>
inline double remg(Rng &rng,double mu,double sigma,double lambda) {
  if(!emg_detail::valid(mu,sigma,lambda)) return special::kNaN;
  return mu+sigma*rng.rnorm()-std::log1p(-rng.runif(0,1))/lambda;
}
}
}
