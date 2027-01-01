#pragma once
#include "../core/libm.hpp"
#include "special.hpp"
#include "tails.hpp"
#include "beta_large.hpp"
#include "compensated_log.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate { namespace missing_detail {
// Shared beta log-coordinate bridge. Contract and numerical limitations:
// dev/research/evaluations/2026-10-31-step7-routines.md (repository root).
typedef special::compensated_log::Number Number;
inline double softplus(double x) { return std::fmax(x,0)+std::log1p(std::exp(-std::abs(x))); }
inline double logprob(double p,bool log_p) {
 if(std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return std::numeric_limits<double>::quiet_NaN();
 return log_p ? p : std::log(p);
}
// r in I_x(c,d)=x^c*y^d*r/B(c,d) by Didonato and Morris's fraction (TOMS 708,
// bfrac). lambda=(c+d)*y-d>=0 is supplied, because x near one would cancel it.
inline double beta_fraction(double x,double y,double c,double d,double lambda) {
 if(!(lambda>=0) || !std::isfinite(lambda)) return special::kNaN;
 const double start=1+lambda,ratio=d/c,c1=1+1/c;
 double p=1,q=c+1,an=0,bn=1,an1=1,bn1=start/c1,r=c1/start;
 for(int n=1;n<=10000;++n) {
  double t=n/c,e=c/q;
  const double w=n*(d-n)*x;
  const double alpha=(p*(p+ratio)*e*e)*(w*x);
  e=(1+t)/(c1+t+t);
  const double beta=n+w/q+e*(start+n*(1+y));
  p=1+t;q+=2;
  t=alpha*an+beta*an1;an=an1;an1=t;
  t=alpha*bn+beta*bn1;bn=bn1;bn1=t;
  const double next=an1/bn1;
  const bool converged=std::abs(next-r)<=2e-16*next;
  r=next;
  if(converged) return r>0?r:special::kNaN;
  an/=bn1;bn/=bn1;an1=r;bn1=1;
 }
 return special::kNaN;
}
// Log of a tail p that the backend gives to full precision, or else from its
// expansion. The prefactor remains in log coordinates even when exp(lx)
// underflows to zero.
inline double beta_logit_density(double t,double a,double b,double coordinate_error);
inline double beta_small(double lx,double ly,double a,double b,double p) {
 const double x=std::exp(lx);
 if(p>=special::ibeta_smallest && lx>std::log(std::numeric_limits<double>::min())) return std::log(p);
 const double prefix=a>=16 && b>=16
   ? beta_logit_density(lx-ly,a,b,0)
   : a*lx+b*ly-cppunivariate::special::log_beta_positive(a,b);
 // Positive hypergeometric series. For b>1 its successive ratio
 // x*(a+b+n)/(a+1+n) decreases, so term*r/(1-r) bounds the
 // entire remaining sum. Unlike a last-update continued-fraction test,
 // this is an exact-arithmetic relative remainder certificate.
 if(a>=16 && b>=16 && x*(1+b/a)<.999) {
   double term=1,sum=1,correction=0;
   for(int n=0;n<100000;++n) {
     const double ratio=x*(1+(b-1)/(a+1+n));
     if(term*ratio/(1-ratio)<=1e-14*sum) return prefix+std::log(sum/a);
     term*=ratio;
     const double y=term-correction,next=sum+y;
     correction=(next-sum)-y;sum=next;
   }
   return cppunivariate::special::kNaN;
 }
 const double y=std::exp(ly);
 return prefix+std::log(beta_fraction(x,y,a,b,x<=y?a-(a+b)*x:(a+b)*y-b));
}
// Two large shapes from rounded log coordinates. The tail multiplies their
// rounding error by its slope, so refuse where that can exceed the contract.
inline double beta_large_log(double lx,double ly,double a,double b,bool lower) {
 namespace bl=special::beta_large;
 if(a==b && lx==ly) return -.6931471805599453;
 if(!std::isfinite(a+b)) return special::kNaN;
 const double mode=special::log_positive_ratio(a,b);
 const auto at=bl::from_offset((lx-ly)-mode,a,b);
 const bool small_lower=at.slope<=0;
 const auto t=bl::tail(at,a,b,small_lower);
 const double error=4*std::numeric_limits<double>::epsilon()*(std::abs(lx)+std::abs(ly)+std::abs(mode));
 if(!(error/t.mills<=2.5e-11*std::max(1.0,std::abs(t.log)))) return special::kNaN;
 return lower==small_lower?t.log:special::fs_log1mexp(t.log);
}
constexpr double beta_small_shape=1.0/32;
inline Number log_beta_defect(double A,double B);
inline double beta_log(double lx,double ly,double a,double b,bool lower) {
 // Exact unit/two-shape antiderivatives bypass backend normalizers that
 // lose relative tail accuracy when long-double promotion is unavailable.
 if(b==1) {
  const double log_hazard=std::log(a)+(lx<-.6931471805599453?std::log(-lx):cppunivariate::special::log_neg_log1mexp(ly));
  const auto tails=cppunivariate::special::tails_from_log_hazard(log_hazard,true);
  return lower?tails.lower:tails.upper;
 }
 if(a==1) return beta_log(ly,lx,b,a,!lower);
 if(b==2) {
  const double la=std::log(a), maximum=std::exp(ly+std::max(0.0,la));
  double log_hazard;
  // The first omitted relative term is <= 2m/(3(1-m)).
  if(maximum<.5 && (2.0/3)*maximum/(1-maximum)<=1e-12)
    log_hazard=(la+std::log1p(a))+2*ly-.69314718055994530942;
  else {
    const double w=std::exp(ly);
    const double aw=w>=std::numeric_limits<double>::min()?a*w:std::exp(la+ly);
    const double first=w<=.5?cppunivariate::special::scaled_positive_deviance(1,-w):-lx-w;
    const double second=cppunivariate::special::scaled_positive_deviance(1,aw);
    log_hazard=cppunivariate::special::log_sum_exp(la+std::log(first),std::log(second));
  }
  const auto tails=cppunivariate::special::tails_from_log_hazard(log_hazard,true);
  return lower?tails.lower:tails.upper;
 }
 if(a==2) return beta_log(ly,lx,b,a,!lower);
 if(special::beta_large::applies(a,b)) return beta_large_log(lx,ly,a,b,lower);
 // A coordinate below the normal range has no digits left, and a small shape
 // keeps its tail visible: I_x(a,b)=x^a/(a*B(a,b)) up to relative a*b*x.
 if(a<=beta_small_shape && lx<-690 && lx+std::log1p(b)<-40) {
  const Number defect=log_beta_defect(a,b);
  const auto tails=cppunivariate::special::tails_from_log_hazard(
    std::log(a)+std::log((defect.high-lx)+defect.low),true);
  return lower?tails.lower:tails.upper;
 }
 if(b<=beta_small_shape && ly<-690 && ly+std::log1p(a)<-40) return beta_log(ly,lx,b,a,!lower);
 const double p=lx<-.6931471805599453 ? cppunivariate::special::ibeta(a,b,std::exp(lx)) : cppunivariate::special::ibetac(b,a,std::exp(ly));
 const double q=ly<-.6931471805599453 ? cppunivariate::special::ibeta(b,a,std::exp(ly)) : cppunivariate::special::ibetac(a,b,std::exp(lx));
 if(p<=q) {
  const double lp=beta_small(lx,ly,a,b,p);
  return lower ? lp : cppunivariate::special::fs_log1mexp(lp);
 }
 const double lq=beta_small(ly,lx,b,a,q);
 return lower ? cppunivariate::special::fs_log1mexp(lq) : lq;
}
// True where rounding the coordinates of a concentrating symmetric model can
// exceed the forward contract.
inline bool beta_center_unresolved(double t,double a) {
 const double coordinate_error=8*std::numeric_limits<double>::epsilon();
 return t!=0 && std::sqrt(a)*coordinate_error>2.5e-11 && std::abs(t)<2*coordinate_error/1e-10;
}
// Bridge from a resolved log odds.
inline double beta_log_from_logit(double t,double a,double b,bool lower) {
 if(a==b) {
  if(t==0) return -0.6931471805599453;
  if(beta_center_unresolved(t,a)) return cppunivariate::special::kNaN;
 }
 return beta_log(-softplus(-t),-softplus(t),a,b,lower);
}
inline double symmetric_beta_logit_density(double t,double a) {
 const double log_slope=cppunivariate::special::log_gamma_ratio(a,0.5,0)-1.26551212348464539649;
 const double h=std::sinh(t*0.25), u=2*h*h;
 double penalty;
 if(std::isfinite(h) && std::log1p(u)==u)
   penalty=((a*h)*h)*4;
 else {
   const double log_cosh=std::abs(t)>4 ? std::abs(t)*0.5-0.6931471805599453+std::log1p(std::exp(-std::abs(t))) : std::log1p(u);
   penalty=(a*log_cosh)*2;
 }
 return log_slope-penalty;
}
// Stirling's normalizer minus two nonnegative Bernoulli deviances.
// u and v are relative displacements of the two beta coordinates.
inline double centered_beta_logit_density(double a,double b,double u,double v) {
 const double large=std::max(a,b),small=std::min(a,b);
 const double logsum=std::log(large)+std::log1p(small/large);
 const double constant=.5*(std::log(a)+std::log(b)-logsum)-.91893853320467274178
   +special::density_stirling_remainder(a+b)-special::density_stirling_remainder(a)-special::density_stirling_remainder(b);
 return constant-special::scaled_positive_deviance(a,u)-special::scaled_positive_deviance(b,v);
}
inline double beta_logit_density(double t,double a,double b,double coordinate_error) {
 if(a==b) return symmetric_beta_logit_density(t,a);
 if(a>=16 && b>=16 && std::isfinite(t)) {
  const double mode=special::log_positive_ratio(a,b),h=std::expm1(t-mode);
  const double large=std::max(a,b),na=a/large,nb=b/large,denom=na*(1+h)+nb;
  const double u=nb*h/denom,v=-na*h/denom;
  if(std::abs(u)<=.5 && std::abs(v)<=.5) {
   const double value=centered_beta_logit_density(a,b,u,v);
   const double ratio=a/b;
   const double mode_error=8*std::numeric_limits<double>::epsilon()*(std::abs(mode)+(ratio>=.5 && ratio<=2?0:1));
   const double error=coordinate_error+mode_error;
   // The log density has slope a*u and curvature n*p*q, p and q the two
   // coordinates. |u|,|v|<=1/2 bounds the latter by 2.25*a*b/n<=2.5*min(a,b).
   const double margin=std::abs(a*u)*error+1.25*std::min(a,b)*error*error;
   if(margin>1e-12*std::max(1.0,std::abs(value))) return special::kNaN;
   return value;
  }
 }
 return -special::log_beta_positive(a,b)-a*special::softplus(-t)-b*special::softplus(t);
}
// Recompute the center before rounding a concentrating log-odds coordinate.
inline double compensated_beta_logit_density(special::compensated_log::Number t,double a,double b,double input_error) {
 const auto mode=special::compensated_log::add(special::compensated_log::logarithm(a),
   special::compensated_log::negative(special::compensated_log::logarithm(b)));
 const auto difference=special::compensated_log::add(t,special::compensated_log::negative(mode));
 const double d=difference.high+difference.low,h=std::expm1(d);
 const double large=std::max(a,b),na=a/large,nb=b/large,denom=na*(1+h)+nb;
 const double u=nb*h/denom,v=-na*h/denom;
 if(!(std::abs(u)<=.5 && std::abs(v)<=.5))
   return beta_logit_density(t.high+t.low,a,b,input_error);
 const double value=centered_beta_logit_density(a,b,u,v);
 const double error=input_error+special::compensated_log::margin(std::abs(std::log(a))+std::abs(std::log(b)))
     +8*std::numeric_limits<double>::epsilon()*std::abs(d);
 const double margin=std::abs(a*u)*error+1.25*std::min(a,b)*error*error;
 return margin<=1e-11*std::max(1.0,std::abs(value))?value:special::kNaN;
}
// Retain q*(x-location)-p*scale before either ratio or beta coordinate
// rounds. Power-of-two scaling and a short product expansion preserve it.
inline bool centered_beta_prime_density(double x,double location,double scale,double a,double b,double &answer) {
 if(a<16 || b<16) return false;
 int es=0,ex=0;
 std::frexp(std::max(a,b),&es);
 std::frexp(std::max(std::abs(x),std::max(std::abs(location),scale)),&ex);
 const double na=std::scalbn(a,-es),nb=std::scalbn(b,-es);
 const double nx=std::scalbn(x,-ex),nl=std::scalbn(location,-ex),ns=std::scalbn(scale,-ex);
 const std::array<double,3> left{{nb,-nb,-na}},right{{nx,nl,ns}};
 std::array<double,6> expansion{};std::size_t length=0;
 for(std::size_t k=0;k<3;++k) {
  const double product=left[k]*right[k];
  const std::array<double,2> pieces{{product,libm::fma(left[k],right[k],-product)}};
  for(double piece:pieces) {
   double carry=piece;
   for(std::size_t j=0;j<length;++j) {
    const double sum=carry+expansion[j];
    expansion[j]=special::addition_residual(carry,expansion[j],sum);carry=sum;
   }
   expansion[length++]=carry;
  }
 }
 double delta=0;for(std::size_t j=0;j<length;++j) delta+=expansion[j];
 const double denom=(nx-nl)+ns,u=delta/(na*denom),v=-delta/(nb*denom);
 if(std::abs(u)>.5 || std::abs(v)>.5 || std::isnan(u) || std::isnan(v)) return false;
 answer=centered_beta_logit_density(a,b,u,v)-special::log_positive_distance(x,location);
 return true;
}
// Symmetric beta density in log odds is g(0)*cosh(t/2)^(-2a).
// log cosh(t/2)<=t^2/8 bounds the relative linear-inverse error.
inline bool symmetric_beta_logit_quantile(double input,double a,double b,
                                          bool lower,bool log_p,double &answer) {
 if(a!=b) return false;
 const double offset=cppunivariate::special::probability_minus_half(input,lower,log_p);
 if(offset==0) {answer=0;return true;}
 const double log_slope=cppunivariate::special::log_gamma_ratio(a,0.5,0)
     -1.26551212348464539649; // log(2*sqrt(pi))
 const double inverse=std::exp(-log_slope);
 const double d=std::isnormal(inverse) ? offset*inverse
     : std::copysign(std::exp(std::log(std::abs(offset))-log_slope),offset);
 if(std::isfinite(d) && (a*d)*d<=1e-12) {answer=d;return true;}
 return false;
}
// beta_log at a log odds, or where it refuses because the rounded logit is too
// coarse, at the binary64 coordinate nearest to it.
inline double beta_log_at_logit(double t,double a,double b,bool lower);
inline double beta_point_density(double s,double A,double B);
inline double beta_density_at_logit(double t,double a,double b) {
 const double value=beta_logit_density(t,a,b,0);
 if(!std::isnan(value)) return value;
 return beta_point_density(std::exp(-softplus(std::abs(t))),t<0?a:b,t<0?b:a);
}
// Newton steps inside a sign bracket [lo,hi] of the log tail. True once a step
// is within rounding of t. False leaves the tightened bracket to bisection. If
// a tail fails the original bracket is restored, since bisection may not need
// that point, and refuses if it does.
template <typename Value>
inline bool beta_logit_newton(double &lo,double &hi,double lp,double a,double b,
                              bool lower,Value value,double &answer) {
 const double first=lo,last=hi;
 double t=lo*.5+hi*.5;
 for(int i=0;i<20;++i) {
  const double v=value(t);
  if(std::isnan(v)) {lo=first;hi=last;return false;}
  if(lower ? v<lp : v>lp) lo=t; else hi=t;
  const double step=(lower?lp-v:v-lp)*std::exp(v-beta_density_at_logit(t,a,b));
  const double next=t+step;
  if(std::abs(step)<=4*std::numeric_limits<double>::epsilon()*std::abs(t)) {answer=next;return true;}
  t=next>lo && next<hi ? next : lo*.5+hi*.5;
 }
 return false;
}
// Invert in log odds, preserving both beta coordinates beyond double's
// probability range. The bisection behind Newton also avoids rounded-to-one inverses.
inline double beta_logit_q(double lp,double a,double b,bool lower) {
 if(std::isnan(lp)) return lp;
 if(lp>-.6931471805599453) return beta_logit_q(cppunivariate::special::fs_log1mexp(lp),a,b,!lower);
 if(lp==-std::numeric_limits<double>::infinity()) return lower ? lp : -lp;
 if(special::beta_large::applies(a,b))
  return special::log_positive_ratio(a,b)+special::beta_large::quantile_offset({lp,0},lower,a,b).high;
 double lo=-1,hi=1;
 auto value=[&](double t) {return beta_log_at_logit(t,a,b,lower);};
 for(int i=0;i<1024 && (lower ? value(lo)>lp : value(lo)<lp);++i) lo*=2;
 for(int i=0;i<1024 && (lower ? value(hi)<lp : value(hi)>lp);++i) hi*=2;
 const double vl=value(lo), vh=value(hi);
 if (!std::isfinite(lo) || !std::isfinite(hi) || std::isnan(vl) || std::isnan(vh) ||
     (lower ? (vl>lp || vh<lp) : (vl<lp || vh>lp)))
   return std::numeric_limits<double>::quiet_NaN();
 double answer=0;
 if(beta_logit_newton(lo,hi,lp,a,b,lower,value,answer)) return answer;
 for(int i=0;i<120;++i) {
  const double mid=lo*.5+hi*.5;
  if(mid==lo || mid==hi) return mid;
  const double v=value(mid);
  if (std::isnan(v)) return v;
  if (mid==0 && v==lp) return mid;
  if(lower ? v<lp : v>lp) lo=mid; else hi=mid;
 }
 // Never return an unverified capped bisection.
 return std::numeric_limits<double>::quiet_NaN();
}
// Polished beta quantile. beta_logit_q resolves a rounded logit t, and
// exponentiating t multiplies its rounding error by |t|. The polish restarts
// from the coordinate s<=1/2 nearest an endpoint on its natural scale and
// compares the tail there with the caller's own probability. Newton's step is
// kept as a second word, so odds, powers and roots of s round only once.
// 1-exp(x) for x<0. expm1 alone would round a complement that a large shape
// then magnifies.
inline Number one_minus_exp(Number x) {
 namespace cl=special::compensated_log;
 if(x.high>-1e-10) {
  const double value=-std::expm1(x.high);
  return cl::sum(value,-std::exp(x.high)*x.low);
 }
 return cl::add({1,0},cl::negative(cl::exponential_negative(x)));
}
struct BetaTarget {
 Number p;     // caller's input, natural or log
 double small; // smaller natural tail
 bool small_lower,lower_tail,log_p;
 // Two-word log of one tail, without a round trip through the other scale.
 Number log_tail(bool lower) const {
  namespace cl=special::compensated_log;
  if(lower==lower_tail) return log_p?p:cl::logarithm(p);
  // exp(p) would be subnormal, so its complement has lost digits.
  if(log_p && p.high<-700) return {special::kNaN,0};
  return log_p?cl::log_one_minus_exp(p):cl::logarithm(cl::add({1,0},cl::negative(p)));
 }
};
inline BetaTarget beta_target(double p,bool lower_tail,bool log_p) {
 const bool small_lower=(log_p?p<=-.69314718055994530942:p<=.5)==lower_tail;
 return {{p,0},special::smaller_probability(p,small_lower,lower_tail,log_p),small_lower,lower_tail,log_p};
}
struct BetaPoint {
 Number small,logit; // coordinate <=1/2, or the logit when it has no normal value
 bool small_lower,natural;
};
// log(A*B(A,B))/A for 0<A<=1/32. Subtracting log gammas would leave an
// absolute error of order epsilon/A. The midpoint series divides by A exactly
// and omits less than 1e-15, and log1p(A/B)/A keeps a second word.
inline Number log_beta_defect(double A,double B) {
 namespace cl=special::compensated_log;
 const double w=1+B+.5*A,h=.5*A,h2=h*h;
 const double slope=special::digamma(w)+h2*(special::psigamma(w,2)/6
   +h2*(special::psigamma(w,4)/120+h2*special::psigamma(w,6)/5040));
 const double ratio=A/B;
 const Number shift=ratio<1e-10?Number{ratio*(1-.5*ratio),0}
   :std::isfinite(ratio)?cl::logarithm(cl::add({1,0},cl::divide({A,0},{B,0})))
   :cl::add(cl::logarithm(A),cl::negative(cl::logarithm(B)));
 return cl::add(cl::sum(special::lgamma1p(A)/A,-slope),cl::divide(shift,{A,0}));
}
inline bool beta_integer_shape(double a,double b) {
 const double small=std::min(a,b);
 return small<=100 && std::floor(small)==small;
}
// -log(B(c,d)) in two words. A small integer shape n makes it the log of
// d*(d+1)...(d+n-1)/(n-1)!, whose running product is kept near one.
inline Number beta_log_normalizer(double c,double d) {
 namespace cl=special::compensated_log;
 const double small=std::min(c,d),large=std::max(c,d);
 if(beta_integer_shape(c,d)) {
  int exponent=0;
  Number product{1,0};
  for(int j=0;j<small;++j) {
   int k=0;std::frexp(large,&k);
   product=cl::multiply(product,cl::divide(cl::sum(std::scalbn(large,-k),std::scalbn(double(j),-k)),{std::max(1.0,double(j)),0}));
   exponent+=k;
   std::frexp(product.high,&k);
   product={std::scalbn(product.high,-k),std::scalbn(product.low,-k)};
   exponent+=k;
  }
  return cl::add(cl::logarithm(product),cl::multiply(cl::log_two(),{double(exponent),0}));
 }
 return {-special::log_beta_positive(c,d),0};
}
// log(tail) in two words where the backend underflows or, with a huge shape,
// loses digits. u is the tail's own coordinate and v its complement; c and d
// are their shapes.
inline Number beta_deep_log(Number u,Number v,double c,double d) {
 namespace cl=special::compensated_log;
 const Number offset=cl::add(cl::multiply(cl::sum(c,d),v),{-d,0});
 const double lambda=offset.high+offset.low,x=u.high,y=v.high;
 const double r=beta_fraction(x,y,c,d,lambda);
 if(std::isnan(r)) return {special::kNaN,0};
 const Number lu=cl::logarithm(u),lv=cl::logarithm(v);
 // Near the mode of two large shapes the powers cancel the normalizer.
 if(c>=16 && d>=16 && lambda<=.5*std::min(c,d) && !beta_integer_shape(c,d))
  return cl::sum(compensated_beta_logit_density(cl::add(lu,cl::negative(lv)),c,d,0),std::log(r));
 return cl::add(cl::add(cl::multiply(lu,{c,0}),cl::multiply(lv,{d,0})),
   cl::add(beta_log_normalizer(c,d),{std::log(r),0}));
}
// The backend loses up to 1e-11 in the tail opposite s when the smaller shape
// is an integer. There the normalizer is exact and beta_deep_log is accurate.
inline bool beta_integer_backend(bool same,double a,double b) {
 return !same && std::max(a,b)>=40 && beta_integer_shape(a,b);
}
// log density of the log odds log(s/(1-s)), where s has shape A.
inline double beta_point_density(double s,double A,double B) {
 const double value=beta_logit_density(std::log(s)-std::log1p(-s),A,B,0);
 if(!std::isnan(value)) return value;
 namespace cl=special::compensated_log;
 return compensated_beta_logit_density(cl::add(cl::logarithm(s),cl::negative(cl::logarithm(cl::sum(1,-s)))),A,B,0);
}
// r in I_x(A,B)=x^A*(1+A*r)/(A*B(A,B)), used for x*(1+B)<=1/4.
inline double beta_series_excess(double x,double A,double B) {
 double term=1,r=0;
 for(int n=1;n<200;++n) {
  term*=(n-B)*x/n;
  r+=term/(A+n);
  if(std::abs(term)<=1e-18*std::abs(r)) break;
 }
 return r;
}
// The quantile for two large shapes, from its offset to log(a/b).
inline BetaPoint beta_large_point(const BetaTarget &target,double a,double b) {
 namespace cl=special::compensated_log;
 namespace bl=special::beta_large;
 const Number d=bl::quantile_offset(target.log_tail(target.small_lower),target.small_lower,a,b);
 const auto at=bl::fine_from_offset(d,a,b);
 const bool lower=at.x.high<=at.y.high;
 const Number value=lower?at.x:at.y;
 if(value.high>=1e-305) return {value,{0,0},lower,true};
 return {{0,0},cl::add(cl::add(cl::logarithm(a),cl::negative(cl::logarithm(b))),d),lower,false};
}
inline BetaPoint beta_polish(double t,const BetaTarget &target,double a,double b) {
 namespace cl=special::compensated_log;
 const bool side=t<0; // s is the lower coordinate
 const BetaPoint plain{{0,0},{t,0},side,false};
 if(!std::isfinite(t)) return plain;
 if(special::beta_large::applies(a,b)) return beta_large_point(target,a,b);
 const double A=side?a:b,B=side?b:a;
 double s=std::exp(-softplus(std::abs(t)));
 const bool same=side==target.small_lower;
 if(a==1 || b==1) {
  // A coordinate u whose complement has shape one obeys P(U<=u)=u^c.
  const bool lower=b==1;
  const Number lu=cl::divide(target.log_tail(lower),{lower?a:b,0});
  const double e=std::exp(lu.high);
  if(e<=.5 && e>=1e-305) return {{e,e*lu.low},{0,0},lower,true};
  if(e<=.5 && std::isfinite(lu.high)) return {{0,0},lower?lu:cl::negative(lu),lower,false};
  const Number rest=one_minus_exp(lu);
  if(e>.5 && rest.high>=1e-305) return {rest,{0,0},!lower,true};
  const Number tiny=target.log_tail(lower);
  if(e>.5 && tiny.high<0) {
   const Number lr=cl::add(cl::logarithm(cl::negative(tiny)),cl::negative(cl::logarithm(lower?a:b)));
   return {{0,0},lower?cl::negative(lr):lr,!lower,false};
  }
  return plain;
 }
 if(A<=beta_small_shape && s*(1+B)<=.25) {
  // Divide the equation by A before solving, otherwise its rounding error
  // is multiplied by 1/A.
  const Number want=cl::add(cl::divide(target.log_tail(side),{A,0}),log_beta_defect(A,B));
  double excess=0;
  Number ls=want;
  for(int i=0;i<60;++i) {
   const double next=std::log1p(A*beta_series_excess(std::exp(ls.high),A,B))/A;
   ls=cl::add(want,{-next,0});
   const bool done=std::abs(next-excess)<=1e-17+1e-16*std::abs(next);
   excess=next;
   if(done) break;
  }
  const double shift=ls.high+std::abs(t)+(s>1e-20?std::log1p(-s):0);
  if(!(std::abs(shift)<=1e-6*std::max(1.0,std::abs(t)))) return plain;
  const double value=std::exp(ls.high);
  if(value>=1e-305) {
   return {{value,value*ls.low},{0,0},side,true};
  }
  return {{0,0},side?ls:cl::negative(ls),side,false};
 }
 if(!(s>=1e-305)) {
  // Only the leading power is left: log(s)=(log(I)+log(A*B(A,B)))/A.
  if(!same || !(-std::abs(t)+std::log(A+B)+std::log(1+1/A)<-40)) return plain;
  const Number constant=cl::add(cl::logarithm(A),{special::log_beta_positive(A,B),0});
  const Number ls=cl::divide(cl::add(target.log_tail(side),constant),{A,0});
  if(!(std::abs(ls.high+std::abs(t))<=1e-8*std::abs(t))) return plain;
  return {{0,0},side?ls:cl::negative(ls),side,false};
 }
 const bool deep=target.small<special::ibeta_smallest || beta_integer_backend(same,a,b);
 double previous=1e-3;
 for(int i=0;i<6;++i) {
  const Number u{s,0},v=cl::sum(1,-s);
  const double lk=beta_point_density(s,A,B);
  double residual,slope;
  if(!deep) {
   const double tail=same?special::ibeta(A,B,s):special::ibetac(A,B,s);
   residual=(target.small-tail)/tail;
   slope=std::exp(lk)/(tail*v.high);
  } else {
   const Number lt=same?beta_deep_log(u,v,A,B):beta_deep_log(v,u,B,A);
   const Number difference=cl::add(target.log_tail(target.small_lower),cl::negative(lt));
   residual=difference.high+difference.low;
   slope=std::exp(lk-lt.high)/v.high;
  }
  const double step=(same?residual:-residual)/slope;
  // The rounded logit is already close. A step that is not small and
  // shrinking means the density or tail failed, so keep the logit.
  if(!(slope>0) || !(std::abs(step)<=previous)) return plain;
  // The neglected second order is about slope*step^2/2.
  if(std::abs(step)*std::max(1.0,slope)<1e-9 || i==5) return {{s,s*step},{0,0},side,true};
  s+=s*step;
  previous=.5*std::abs(step);
 }
 return plain;
}
// Lower coordinate, odds lower/upper and log odds of a polished point.
inline double beta_lower_coordinate(const BetaPoint &q) {
 if(!q.natural) return q.logit.high<-40?std::exp(q.logit.high)*(1+q.logit.low)
   :std::exp(-softplus(-q.logit.high));
 if(q.small_lower) return q.small.high+q.small.low;
 return special::compensated_log::add({1,0},special::compensated_log::negative(q.small)).high;
}
inline Number beta_odds(const BetaPoint &q) {
 namespace cl=special::compensated_log;
 const Number other=cl::add({1,0},cl::negative(q.small));
 return q.small_lower?cl::divide(q.small,other):cl::divide(other,q.small);
}
// scale*exp(v/k) and scale*r^(1/k), with the second words restored.
inline double scaled_exp_root(double scale,Number v,double k) {
 namespace cl=special::compensated_log;
 if(!std::isfinite(v.high)) return special::scaled_exp(scale,v.high);
 const Number root=cl::divide(v,{k,0});
 const Number sum=cl::add(root,cl::logarithm(scale));
 if(!std::isfinite(root.high)) return special::scaled_exp(scale,root.high);
 const double result=std::exp(sum.high);
 return result>0 && std::isfinite(result)?result*(1+sum.low):result;
}
// scale*sqrt(square*odds).
inline double scaled_root_odds(double scale,double square,const BetaPoint &q) {
 namespace cl=special::compensated_log;
 if(q.natural) {
  const Number v=cl::multiply(beta_odds(q),{square,0});
  if(v.high>1e-280 && std::isfinite(v.high)) {
   const double h=std::sqrt(v.high),low=(libm::fma(-h,h,v.high)+v.low)/(2*h);
   const double result=libm::fma(scale,h,scale*low);
   if(std::isnormal(result) && scale>1e-290) return result;
  }
 }
 const Number logit=q.natural?cl::logarithm(beta_odds(q)):q.logit;
 if(!std::isfinite(logit.high)) return logit.high>0?logit.high:0;
 return scaled_exp_root(scale,cl::add(logit,cl::logarithm(square)),2);
}
inline double scaled_root(double scale,Number r,double k) {
 const double inverse=1/k;
 if(k==1) {
  const double result=libm::fma(scale,r.high,scale*r.low);
  if(std::isnormal(result) && scale>1e-290) return result;
 } else if(std::isnormal(inverse)) {
  const double low=(libm::fma(-inverse,k,1.0)/k)*std::log(r.high)+inverse*(r.low/r.high);
  const double value=libm::pow(r.high,inverse),power=libm::fma(value,std::expm1(low),value);
  const double result=scale*power;
  if(std::abs(low)<.5 && std::isnormal(power) && std::isnormal(result)) return result;
 }
 return scaled_exp_root(scale,special::compensated_log::logarithm(r),k);
}
inline double scaled_odds_root(double scale,const BetaPoint &q,double k) {
 return q.natural?scaled_root(scale,beta_odds(q),k):scaled_exp_root(scale,q.logit,k);
}
// min+scale*odds^(1/k). Near odds one the center min+scale is formed first,
// because min may cancel it.
inline double shifted_odds_root(double location,double scale,const BetaPoint &q,double k) {
 double logit=q.logit.high;
 if(q.natural) {
  const Number r=beta_odds(q);
  logit=std::log(r.high)+r.low/r.high;
 }
 if(std::abs(logit/k)<.5) return special::shifted_scaled_power_quantile(location,scale,logit,k);
 return location+scaled_odds_root(scale,q,k);
}
// Smaller tail at a two-word coordinate s<=1/2, natural or as a two-word log.
struct BetaTail {
 double natural;
 Number log;
 bool lower,in_log;
 double probability(bool lower_tail,bool log_p) const {
  if(!in_log) return special::small_tail_probability(natural,lower,lower_tail,log_p);
  if(lower==lower_tail && log_p) return log.high+log.low;
  const double small=std::exp(log.high)*(1+log.low);
  return lower==lower_tail?small:(log_p?std::log1p(-small):1-small);
 }
};
// The tails from log(s), for x*(1+B)<=1/4 with x=exp(log(s)), possibly zero.
inline BetaTail beta_leading_tail(Number ls,bool s_lower,double A,double B) {
 namespace cl=special::compensated_log;
 const double excess=A*beta_series_excess(std::exp(ls.high),A,B);
 const Number constant=A<=beta_small_shape?cl::multiply(log_beta_defect(A,B),{-A,0})
   :cl::add(cl::negative(cl::logarithm(A)),beta_log_normalizer(A,B));
 const Number li=cl::add(cl::multiply(ls,{A,0}),cl::add(constant,{std::log1p(excess),0}));
 if(li.high<=-.6931471805599453) return {special::kNaN,li,s_lower,true};
 return {-std::expm1(li.high)-std::exp(li.high)*li.low,{0,0},!s_lower,false};
}
// The backend sees s rounded. The density restores the second word, which the
// tail multiplies by its elasticity. Returns NaN where neither route resolves.
inline BetaTail beta_tail(Number s,bool s_lower,double a,double b) {
 namespace cl=special::compensated_log;
 const double A=s_lower?a:b,B=s_lower?b:a;
 if(A<=beta_small_shape && s.high*(1+B)<=.25) return beta_leading_tail(cl::logarithm(s),s_lower,A,B);
 if(special::beta_large::applies(a,b)) {
  // The coordinate is good to about 1e-31, which the slope multiplies.
  const Number rest=cl::add({1,0},cl::negative(s));
  const auto at=special::beta_large::from_coordinate(s_lower?s:rest,s_lower?rest:s,a,b);
  const bool lower=at.slope<=0;
  const auto t=special::beta_large::tail(at,a,b,lower);
  if(!(1e-31/t.mills<=1e-11*std::max(1.0,std::abs(t.log)))) return {special::kNaN,{special::kNaN,0},lower,true};
  if(t.natural>1e-290) return {t.natural,{0,0},lower,false};
  return {special::kNaN,{t.log,0},lower,true};
 }
 double tail=special::ibeta(A,B,s.high);
 const bool same=tail<=.5;
 if(!same) tail=special::ibetac(A,B,s.high);
 if(tail>=special::ibeta_smallest && !beta_integer_backend(same,a,b)) {
  const double shift=std::exp(beta_point_density(s.high,A,B))/(1-s.high)*(s.low/s.high);
  if(std::abs(shift)<=1e-6*tail) return {tail+(same?shift:-shift),{0,0},same==s_lower,false};
 }
 const Number v=cl::add({1,0},cl::negative(s));
 const Number lt=same?beta_deep_log(s,v,A,B):beta_deep_log(v,s,B,A);
 return {special::kNaN,lt,same==s_lower,true};
}
inline double beta_log_at_logit(double t,double a,double b,bool lower) {
 const double value=beta_log(-softplus(-t),-softplus(t),a,b,lower);
 const double s=std::exp(-softplus(std::abs(t)));
 if(!std::isnan(value) || !(s>=1e-305)) return value;
 return beta_tail({s,0},t<0,a,b).probability(lower,true);
}
// The same at two-word odds lower/upper. Odds outside the normal range, and
// anything unresolved, stay with the logarithmic bridge.
inline double beta_odds_probability(Number odds,Number logit,double a,double b,bool lower_tail,bool log_p,double fallback_logit) {
 namespace cl=special::compensated_log;
 if(odds.high>1e-290 && odds.high<1e290) {
  const bool lower=odds.high<=1;
  const Number total=cl::add({1,0},odds);
  const double result=beta_tail(lower?cl::divide(odds,total):cl::divide({1,0},total),lower,a,b)
      .probability(lower_tail,log_p);
  if(!std::isnan(result)) return result;
 }
 const bool lower=logit.high<0;
 if(-std::abs(logit.high)+std::log1p(lower?b:a)<-40) {
  const double result=beta_leading_tail(lower?logit:cl::negative(logit),lower,lower?a:b,lower?b:a)
      .probability(lower_tail,log_p);
  if(result<=(log_p?0:1)) return result;
 }
 const double lp=beta_log_from_logit(fallback_logit,a,b,lower_tail);
 return log_p?lp:std::exp(lp);
}
// The same at odds (x/scale)^k for a positive two-word x.
inline double beta_power_probability(Number x,double scale,double k,double a,double b,
                                     bool lower_tail,bool log_p,double fallback_logit) {
 namespace cl=special::compensated_log;
 const Number ratio=cl::divide(x,{scale,0});
 const bool normal=ratio.high>1e-290 && ratio.high<1e290;
 if(k==1 && normal) return beta_odds_probability(ratio,{0,0},a,b,lower_tail,log_p,fallback_logit);
 const Number logratio=normal?cl::logarithm(ratio):cl::add(cl::logarithm(x),cl::negative(cl::logarithm(scale)));
 const Number logit=cl::multiply(logratio,{k,0});
 const double value=std::exp(logit.high);
 if(!(value>1e-290 && value<1e290))
  return beta_odds_probability({special::kNaN,0},logit,a,b,lower_tail,log_p,fallback_logit);
 const Number rounding=cl::add(logit,cl::negative(cl::logarithm(value)));
 return beta_odds_probability(cl::sum(value,value*rounding.high),logit,a,b,lower_tail,log_p,fallback_logit);
}
} }
