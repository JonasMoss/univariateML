#pragma once
#include "../../special/skew_probability.hpp"
#include "wedge.hpp"
#include "../../special/skew_t_angular.hpp"
#include "../lst/dpqr.hpp"
#include "../sn/dpqr.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate { namespace st_detail {
inline bool valid(double xi,double omega,double alpha,double nu) {
 return std::isfinite(xi)&&std::isfinite(omega)&&omega>0&&std::isfinite(alpha)&&std::isfinite(nu)&&nu>0;
}
// The direct log-beta difference loses precision at large degrees of
// freedom. The same gamma-ratio expansion is used by the half-t fitter.
inline double logmode(double nu) {
 return special::log_t_mode(nu);
}
inline double log_t_density(double logabs,double nu) {
 return student_detail::logdensity_log(logabs,nu);
}
// The thin wedge P(X<-t), t>0, for 0.05<=nu<=100. Its integrand is a power of a
// ratio scaled by the value at the edge theta=atan(1/a), and that edge value
// (1+t^2*(1+a^2)/nu)^(-nu/2) is kept as a two-word log. The logarithmic route
// in wedge.hpp loses about |log P| units instead.
// The ratio is 1+excess with excess=square*(cot(angle)^2-a^2)/edge, and the
// difference of cotangents is formed from the difference of the angles, so
// rounding the edge is not multiplied by nu/2.
struct Wedge {
 double theta,a,square,edge,half,power;
 double operator()(double u) const {
  // power is one from nu=8 on.
  const double left=power==1?1-u:-std::expm1(power*std::log(u)),w=power==1?u:1-left<.5?std::pow(u,power):1-left;
  const double sine=std::sin(theta*w);
  if(!(sine>0)) return 0;
  const double difference=std::sin(theta*left)/sine/std::sin(theta);
  const double excess=square*difference/edge*(std::cos(theta*w)/sine+a);
  return std::exp(-half*std::log1p(excess))*power*(w/u);
 }
 double panel(double l,double r) const {
  const double mid=(l+r)*.5,width=(r-l)*.5;
  double sum=0;
  for(int i=0;i<8;++i) sum+=st_wedge_detail::weights[i]
    *((*this)(mid-width*st_wedge_detail::nodes[i])+(*this)(mid+width*st_wedge_detail::nodes[i]));
  return width*sum;
 }
 double adaptive(double l,double r,double whole,double tolerance,int depth) const {
  const double mid=(l+r)*.5,left=panel(l,mid),right=panel(mid,r),value=left+right;
  if(std::abs(value-whole)<tolerance) return value;
  if(depth==0 || !std::isfinite(value)) return special::kNaN;
  return adaptive(l,mid,left,tolerance*.5,depth-1)+adaptive(mid,r,right,tolerance*.5,depth-1);
 }
};
inline missing_detail::BetaTail thin_tail(double t,double a,double nu) {
 namespace cl=special::compensated_log;
 const missing_detail::BetaTail failed{special::kNaN,{0,0},true,false};
 if(!(nu>=.05 && nu<=100) || !(t>1e-140 && std::isfinite(t)) || !(a<1e10)) return failed;
 // Past t=1e100 the added ones vanish and t^2/nu cancels from the ratio.
 const bool far=t>1e100;
 const auto square=far?missing_detail::Number{1,0}:cl::divide(cl::multiply({t,0},{t,0}),{nu,0});
 const auto edge=cl::add({far?0.0:1.0,0},cl::multiply(square,cl::add({1,0},cl::multiply({a,0},{a,0}))));
 const Wedge f{std::atan2(1.,a),a,square.high,edge.high,.5*nu,std::max(1.,8/nu)};
 const double whole=f.panel(0,1),value=whole>0?f.adaptive(0,1,whole,1e-13*whole,10):0;
 if(!(value>0) || !std::isfinite(value)) return failed;
 const double factor=value*f.theta/cppunivariate::pi;
 auto log_edge=cl::logarithm(edge);
 if(far) log_edge=cl::add(log_edge,cl::add(cl::multiply(cl::logarithm(t),{2,0}),cl::negative(cl::logarithm(nu))));
 const auto kernel=cl::multiply(log_edge,{-.5*nu,0});
 const double natural=std::exp(kernel.high)*(1+kernel.low)*factor;
 if(natural>=1e-290) return {natural,{0,0},true,false};
 return {special::kNaN,cl::add(kernel,{std::log(factor),0}),true,true};
}
// P(X>z) for the standardized law with alpha>0 and z>0, as the two-sided
// Student tail less the thin wedge. NaN where the logarithmic route must serve.
inline missing_detail::BetaTail upper_tail(double z,double a,double nu,double log_thin) {
 namespace cl=special::compensated_log;
 auto wide=student_detail::two_sided({z,0},nu,nu);
 const auto thin=thin_tail(z,a,nu);
 double ratio;
 if(!wide.in_log && !thin.in_log && !std::isnan(thin.natural)) ratio=thin.natural/wide.natural;
 else {
  const auto lt=thin.in_log?thin.log:thin.natural>0?cl::logarithm(thin.natural):missing_detail::Number{log_thin,0};
  const auto difference=cl::add(lt,cl::negative(wide.in_log?wide.log:cl::logarithm(wide.natural)));
  ratio=std::exp(difference.high);
 }
 const double kept=wide.lower?special::kNaN:1-ratio;
 if(!(kept>0)) return {special::kNaN,{0,0},false,false};
 wide.natural*=kept;
 wide.log=cl::add(wide.log,{std::log(kept),0});
 return wide;
}
inline double standardize(double x,double xi,double omega) {
 double z=static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(x)-xi)/omega);
 if(!std::isfinite(z)&&std::isfinite(x)) {
  double alternative=x/omega-xi/omega;
  if(std::isfinite(alternative))z=alternative;
 }
 return z;
}
inline double logdensity(double x,double xi,double omega,double alpha,double nu) {
 const double z=standardize(x,xi,omega);
 if(!std::isfinite(z))return special::kNegInf;
 const double logh=(alpha==0||z==0)?special::kNegInf:
   std::log(std::abs(alpha))+std::log(std::abs(z))
   -std::log(std::hypot(std::sqrt(nu),z))+0.5*std::log(nu+1);
 const bool negative=(alpha<0)!=(z<0);
 const double lc=student_detail::probability_log(logh,negative,nu+1,true,true);
 return std::log(2.)-std::log(omega)+log_t_density(std::log(std::abs(z)),nu)+lc;
}
}}
namespace cppunivariate { namespace distributions {
inline double dst(double x,double xi,double omega,double alpha,double nu,bool log) {
 if(!st_detail::valid(xi,omega,alpha,nu)||std::isnan(x))return special::kNaN;
 double v=st_detail::logdensity(x,xi,omega,alpha,nu);return log?v:std::exp(v);
}
inline double pst(double q,double xi,double omega,double alpha,double nu,bool lower_tail,bool log_p) {
 if(!st_detail::valid(xi,omega,alpha,nu)||std::isnan(q))return special::kNaN;
 if(alpha==0)return plst(q,xi,omega,nu,lower_tail,log_p);
 double z=st_detail::standardize(q,xi,omega),a=alpha;
 if(a<0){a=-a;z=-z;lower_tail=!lower_tail;}
 if(!std::isfinite(z)){double lp=((z>0)==lower_tail)?0:special::kNegInf;return log_p?lp:std::exp(lp);}
 if(std::abs(z)<1e-10/(1+a)) {
  const double p0=std::atan2(1.,a)/cppunivariate::pi;
  const double slope=std::exp(st_detail::logmode(nu));
  const double lp0=std::log(p0)+std::log1p(z*slope/p0);
  const double result=lower_tail?lp0:special::fs_log1mexp(lp0);
  return log_p?result:std::exp(result);
 }
 // A subnormal h can lose the ray scale even when nu*h is ordinary.
 // For rho=|z|/sin(theta)<=2, a Gamma mixture gives a relative CDF
 // difference <=512*(1/sqrt(nu)+1/sqrt(nu0)). Evaluating at nu0
 // keeps h representable; the allowance covers central and thin masses.
 double bridge_error=0;
 if(a>=1e6 && nu>1e32 && std::abs(z)<=2*std::sin(std::atan2(1.,a))) {
  bridge_error=-std::log1p(-512*(1/std::sqrt(nu)+1/std::sqrt(1e32)));
  nu=1e32;
 }
 if(a<1e6 && z!=0) {
  const double direct=(z<0?st_detail::thin_tail(-z,a,nu)
    :st_detail::upper_tail(z,a,nu,special::kNaN)).probability(lower_tail,log_p);
  if(!std::isnan(direct)) return direct;
 }
 bool ok=true;
 double thin_error=0;
 const bool protected_wedge=a>=1e6;
 const double thin=protected_wedge
   ? special::skew_t_angular::thin_log(std::abs(z),a,nu,ok,thin_error)
   : st_wedge_detail::thin_log(std::abs(z),a,nu,ok);
 if(!ok)return special::kNaN;
 thin_error+=bridge_error;
 if(protected_wedge && z<=0)
  return special::skew_probability::enclose(thin,thin_error,true,lower_tail,log_p);
 double lp;
 if(z<=0)lp=lower_tail?thin:special::fs_log1mexp(thin);
 else {
  const double wide=std::log(2.)+student_detail::probability_log(std::log(z),true,nu,true,true);
  const double upper=wide+special::fs_log1mexp(thin-wide);
  if(protected_wedge) {
   // F(z)=P(|T_nu|<=z)+thin(z). This avoids subtracting the
   // nearly unit broad survival when the positive CDF is small.
   const double lr=2*std::log(z)-std::log(nu);
   const double central=missing_detail::beta_log(-special::softplus(-lr),-special::softplus(lr),.5,nu*.5,true);
   const double lower=special::log_sum_exp(central,thin);
   const bool from_lower=lower<upper;
   const double base_margin=2e-12+bridge_error+16*std::numeric_limits<double>::epsilon()*(1+std::abs(from_lower?central:wide));
   const double low=from_lower?special::log_sum_exp(central-base_margin,thin-thin_error)
       :special::log_diff_exp(wide-base_margin,std::min(0.,thin+thin_error));
   const double high=from_lower?special::log_sum_exp(central+base_margin,thin+thin_error)
       :special::log_diff_exp(std::min(0.,wide+base_margin),thin-thin_error);
   return special::skew_probability::bounds(from_lower?lower:upper,low,high,from_lower,lower_tail,log_p);
  } else {
   const double direct=st_detail::upper_tail(z,a,nu,thin).probability(lower_tail,log_p);
   if(!std::isnan(direct)) return direct;
   lp=lower_tail?special::fs_log1mexp(upper):upper;
  }
 }
 return log_p?lp:std::exp(lp);
}
inline double qst(double p,double xi,double omega,double alpha,double nu,bool lower_tail,bool log_p) {
 if(!st_detail::valid(xi,omega,alpha,nu)||std::isnan(p)||(log_p?p>0:(p<0||p>1)))return special::kNaN;
 if(alpha==0)return qlst(p,xi,omega,nu,lower_tail,log_p);
 // At alpha=+/-1 the thin-side probability at the origin is exactly 1/4.
 // Retain the binary64 logarithmic input's offset from the exact log(1/4).
 if((alpha==1&&lower_tail)||(alpha==-1&&!lower_tail)) {
  const double residual=2.3190468138462995584e-17;
  const double delta=log_p ? .25*std::expm1((p+2*std::log(2.))+2*residual) : p-.25;
  if(std::abs(delta)<1e-12) {
   const double z=delta/std::exp(st_detail::logmode(nu));
   return xi+omega*(lower_tail?z:-z);
  }
 }
 const bool original_lower=lower_tail;
 double lp=log_p?p:std::log(p);
 if(lp==special::kNegInf)return lower_tail?special::kNegInf:special::kPosInf;
 if(lp==0)return lower_tail?special::kPosInf:special::kNegInf;
 if(lp>-std::log(2.)){lp=special::fs_log1mexp(lp);lower_tail=!lower_tail;}
 double lo=-1,hi=1;
 // The log tail falls by at most nu per unit of log|t|, so an endpoint may move
 // by half of exp((q-lp)/nu) at once. The largest double is tested as well.
 const double largest=std::numeric_limits<double>::max();
 const auto farther=[&](double t,double q) {
  const double next=t*std::max(2.,.5*std::exp(std::min(700.,(q-lp)/nu)));
  return std::isfinite(next)?next:std::copysign(largest,t);
 };
 for(int k=0;k<1024;++k){double q=pst(lo,0,1,alpha,nu,lower_tail,true);if(std::isnan(q))return q;if(lower_tail?q<=lp:q>=lp)break;if(lo==-largest)return special::kNegInf;lo=farther(lo,q);}
 for(int k=0;k<1024;++k){double q=pst(hi,0,1,alpha,nu,lower_tail,true);if(std::isnan(q))return q;if(lower_tail?q>=lp:q<=lp)break;if(hi==largest)return special::kPosInf;hi=farther(hi,q);}
 // Newton steps on the log tail inside the bracket. Bisection finishes what
 // they leave, so every failure still ends in a checked bracket or a NaN.
 // A failed tail restores the bracket, since bisection may not need it.
 const double first=lo,last=hi;
 double t0=lo/2+hi/2;
 for(int k=0;k<24;++k) {
  const double v=pst(t0,0,1,alpha,nu,lower_tail,true);
  if(std::isnan(v)){lo=first;hi=last;break;}
  if(lower_tail?v<lp:v>lp)lo=t0;else hi=t0;
  const double step=(lower_tail?lp-v:v-lp)*std::exp(v-dst(t0,0,1,alpha,nu,true));
  const double next=t0+step;
  if(std::abs(step)<=4*std::numeric_limits<double>::epsilon()*std::abs(t0) && next>=lo && next<=hi){lo=hi=next;break;}
  t0=next>lo&&next<hi?next:lo/2+hi/2;
 }
 for(int k=0;k<1200;++k){double mid=lo/2+hi/2;if(mid==lo||mid==hi)break;double q=pst(mid,0,1,alpha,nu,lower_tail,true);if(std::isnan(q))return q;if(lower_tail?q<lp:q>lp)lo=mid;else hi=mid;}
 double z=lo/2+hi/2;
 // The search compares rounded logarithms. One Newton step against the
 // caller's p, in the tail holding the quantile, removes that rounding.
 const double a=std::abs(alpha),t=alpha<0?-z:z;
 const auto target=missing_detail::beta_target(p,original_lower==(alpha>0),log_p);
 if(t!=0 && (t<0)==target.small_lower) {
  bool ok=true;double error=0;
  auto tail=t<0?st_detail::thin_tail(-t,a,nu):st_detail::upper_tail(t,a,nu,special::kNaN);
  if(t>0 && !tail.in_log && std::isnan(tail.natural)) tail=st_detail::upper_tail(t,a,nu,a>=1e6?special::skew_t_angular::thin_log(t,a,nu,ok,error):st_wedge_detail::thin_log(t,a,nu,ok));
  const double ld=dst(t,0,1,a,nu,true);
  double step=special::kNaN;
  if(ok && !tail.in_log && target.small>=1e-290)
   step=(tail.natural-target.small)/tail.natural*std::exp(std::log(tail.natural)-ld);
  else if(ok && tail.in_log) {
   const auto difference=special::compensated_log::add(tail.log,special::compensated_log::negative(target.log_tail(target.small_lower)));
   step=(difference.high+difference.low)*std::exp(tail.log.high-ld);
  }
  if((t<0)!=(alpha<0)) step=-step;
  if(std::abs(step)<=1e-9*std::abs(t)) z+=step;
 }
 return xi+omega*z;
}
template<class Rng> inline double rst(Rng& rng,double xi,double omega,double alpha,double nu) {
 if(!st_detail::valid(xi,omega,alpha,nu))return special::kNaN;
 const double den=std::hypot(1.,alpha),z=alpha/den*std::abs(rng.rnorm())+rng.rnorm()/den;
 return xi+omega*z/std::sqrt(rng.rgamma(nu/2,2/nu));
}
}}
