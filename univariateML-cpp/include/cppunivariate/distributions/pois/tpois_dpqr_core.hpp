#pragma once
#include "../../core/libm.hpp"
#include "tpois_profile.hpp"
#include "../../special/tails.hpp"
#include "../../special/compensated_log.hpp"
#include "../../special/count_tails.hpp"
#include "../pois/dpqr.hpp"
#include "../binom/dpqr.hpp"
namespace cppunivariate { namespace truncated_detail {
// Masses of the parent law relative to one cell, going up or down from it.
// This is a law for special::count_tails, which sums it by quadrature where it
// is wide. With mean m, counts x and y=size-x, and t=+-(skip+s),
//   log p(x+t)/p(x) = t*log(p*y/(q*x)) + bend(x,t) + bend(y,-t),
// see factorial_bend; a Poisson count has no y. Away from the mode every large
// term is negative: nothing cancels, however far out the window lies and however
// large the counts are.
struct RelativeLaw {
 double base,other,parameter,size,last,skip,sign,complement,offset,slope;
 // cells base+sign*(skip+s) for 0<=s<=reach-skip.
 RelativeLaw(double x,int direction,double reach,double first,double p,double n)
     : base(x),other(n<0?special::kPosInf:n-x),parameter(p),size(n),last(reach-first),skip(first),
       sign(direction),complement(n<0?1:1-p) {
   namespace two=special::compensated_log;
   const two::Number mean=n<0?two::Number{p,0}:two::multiply({n,0},{p,0});
   const two::Number d=two::add(mean,{-x,0});
   offset=d.high+d.low; // mean-base
   const double odds=n<0?std::log(p):std::log(p)-std::log1p(-p);
   if(x==0)slope=n<0?odds:odds+std::log(n);
   else if(n>=0 && other==0)slope=odds-std::log(n);
   else if(std::abs(offset)<=.5*complement*x)slope=std::log1p(offset/(complement*x));
   else slope=n<0?special::log_positive_ratio(p,x):odds+special::log_positive_ratio(other,x);
 }
 double log_mass(double s) const {
   const double t=sign*(skip+s);
   return t*slope+special::count_tails::factorial_bend(base,t)
     +(size<0?0:special::count_tails::factorial_bend(other,-t));
 }
 double step(double s) const {
   const double t=sign*(skip+s),x=base+t;
   if(size<0)return sign>0?parameter/(x+1):x/parameter;
   const double y=other-t;
   return sign>0?(parameter/complement)*(y/(x+1)):(complement/parameter)*(x/(y+1));
 }
 double scale(double s) const {
   const double t=skip+s,x=std::max(0.,base+sign*t)+1,y=std::max(0.,other-sign*t)+1;
   const double change=sign>0?(offset-t-complement)/(complement*x)
     :(-offset-t-(size<0?0:parameter))/(size<0?parameter:parameter*y);
   return special::count_tails::smooth_scale(change,1/x+1/y,std::min(x,y));
 }
 // The ratios decrease away from the mode.
 double remainder(double s) const {const double h=step(s);return h<1?h/(1-h):special::kPosInf;}
 bool closes(double) const {return false;}
 bool moves() const {return false;}
 void move(double) {}
 double log_closed(double) const {return special::kNaN;}
};
// From here on a count and its neighbour can be the same double.
constexpr double kDenseCounts=4503599627370496.0;
// Positive masses relative to a retained mode.
struct RelativeMass {double mode,logsum;bool ok;};
inline double probability_log_ratio(double k,double parameter,double size) {
 if(size<0)return special::log_positive_ratio(parameter,k+1);
 const auto left=special::compensated_log::multiply(special::compensated_log::sum(size,-k),{parameter,0});
 const auto right=special::compensated_log::multiply({k+1,0},special::compensated_log::sum(1,-parameter));
 const auto delta=special::compensated_log::add(left,special::compensated_log::negative(right));
 if(std::abs(delta.high)<=.5*right.high) {
   const auto ratio=special::compensated_log::divide(delta,right);
   return std::log1p(ratio.high+ratio.low);
 }
 const auto difference=special::compensated_log::add(special::compensated_log::logarithm(left),special::compensated_log::negative(special::compensated_log::logarithm(right)));
 return difference.high+difference.low;
}
// Cells x with below<x<=hi. The open lower end stays exact above 2^53.
inline RelativeMass probability_mass(double parameter,double below,double hi,double size) {
 const double lo=below+1,centre=size<0?parameter:libm::fma(size,parameter,parameter);
 const double mode=std::floor(std::max(lo,std::min(hi,centre)));
 if(!std::isfinite(mode))return {0,0,false};
 const bool dense=mode>=kDenseCounts,open=dense && centre<=below;
 if(dense || hi-lo>2*special::count_tails::kDirectTerms) {
   const double cell=open?below:mode,first=open?1:0;
   const RelativeLaw up(cell,1,hi-cell,first,parameter,size);
   if(dense || up.scale(0)>=special::count_tails::kSmoothStart) {
     double logsum=special::count_tails::log_tail(up);
     const double reach=(cell-below)-1;
     if(reach>0)logsum=special::log_sum_exp(logsum,
         special::count_tails::log_tail(RelativeLaw(cell,-1,reach,1,parameter,size)));
     return {cell,logsum,std::isfinite(logsum)};
   }
 }
 double total=1,total_error=0;
 for(int direction:{-1,1}) {
   double k=mode,logw=0,log_error=0;bool closed=false;
   // Narrow windows, and laws under a thousand cells wide: always far fewer.
   for(int j=0;j<2000000;++j) {
     if((direction<0 && k<=lo)||(direction>0 && k>=hi)){closed=true;break;}
     const double next=k+direction;
     const double lr=direction>0?probability_log_ratio(k,parameter,size):-probability_log_ratio(next,parameter,size);
     const double step=lr-log_error,newlog=logw+step;
     log_error=(newlog-logw)-step;logw=newlog;k=next;
     const double w=std::exp(logw),addition=w-total_error,newtotal=total+addition;
     total_error=(newtotal-total)-addition;total=newtotal;
     const double ratio=std::exp(lr);
     if(ratio<1 && w*ratio/(1-ratio)<1e-17*total){closed=true;break;}
   }
   if(!closed && !((direction<0 && k<=lo)||(direction>0 && k>=hi)))return {0,0,false};
 }
 return {mode,std::log(total),std::isfinite(total)};
}
inline double probability_log_weight(double x,double mode,double parameter,double size) {
 const double distance=std::abs(x-mode);
 if(distance<=1000 && std::max(x,mode)<kDenseCounts) {
   // Short walks round least.
   const int direction=x>mode?1:-1;double k=mode,value=0,error=0;
   while(k!=x) {
     const double next=k+direction;
     const double ratio=direction>0?probability_log_ratio(k,parameter,size):-probability_log_ratio(next,parameter,size);
     const double adjusted=ratio-error,sum=value+adjusted;error=(sum-value)-adjusted;value=sum;k=next;
   }
   return value;
 }
 return RelativeLaw(mode,x>mode?1:-1,distance,0,parameter,size).log_mass(distance);
}
inline double probability_interval_ratio(const RelativeMass &part,const RelativeMass &whole,double parameter,double size) {
 if(!part.ok || !whole.ok)return special::kNaN;
 return probability_log_weight(part.mode,whole.mode,parameter,size)+part.logsum-whole.logsum;
}
inline double evaluate(bool cdf,double x,double parameter,double a,double b,double size,bool lower,bool logarithm) {
 const double nan=std::numeric_limits<double>::quiet_NaN();
 if(std::isnan(x)||parameter<0||!std::isfinite(parameter)||(size>=0&&parameter>1)||std::isnan(a)||std::isnan(b)||a>=b)return nan;
 const double below=std::max(-1.,std::floor(a)),hi=std::min(std::floor(b),size<0?INFINITY:size);
 const double lo=below+1>below?below+1:std::nextafter(below,INFINITY);
 if(lo>hi)return nan;
 if(parameter==0 || (size>=0 && parameter==1)) {
   const double point=parameter==0?0:size;
   if(point<lo||point>hi)return nan;
   const double value=cdf?(lower?double(x>=point):double(x<point)):double(x==point);
   return logarithm?std::log(value):value;
 }
 if(lo==0 && ((size<0 && hi==INFINITY)||(size>=0 && hi==size)))
   return cdf?(size<0?distributions::ppois(x,parameter,lower,logarithm):distributions::pbinom(x,size,parameter,lower,logarithm))
     :(size<0?distributions::dpois(x,parameter,logarithm):distributions::dbinom(x,size,parameter,logarithm));
 if(!cdf && (!std::isfinite(x)||x<lo||x>hi||x!=std::floor(x)))return logarithm?special::kNegInf:0;
 if(cdf) {
   x=std::floor(x);
   if(x<lo)return logarithm?(lower?special::kNegInf:0):double(!lower);
   if(x>=hi)return logarithm?(lower?0:special::kNegInf):double(lower);
   if(size>=0 && parameter==.5 && lo+hi==size && 2*x+1==size)return logarithm?-.69314718055994530942:.5;
 }
 const auto whole=probability_mass(parameter,below,hi,size);
 if(!whole.ok)return nan;
 double lp;
 if(!cdf)lp=probability_log_weight(x,whole.mode,parameter,size)-whole.logsum;
 else {
   const auto left=probability_mass(parameter,below,x,size),right=probability_mass(parameter,x,hi,size);
   const double l=probability_interval_ratio(left,whole,parameter,size),u=probability_interval_ratio(right,whole,parameter,size);
   const auto tails=l<u?special::tails_from_log(l,true):special::tails_from_log(u,false);
   return special::tail_probability(tails,lower,logarithm);
 }
 return logarithm?lp:std::exp(lp);
}
inline double quantile(double p,double parameter,double a,double b,double size,bool lower,bool logp,bool fuzz=true) {
  const double below=std::max(-1.,std::floor(a)),lo=below+1>below?below+1:std::nextafter(below,INFINITY);
  const double lp=logp?p:std::log(p),hi=std::min(std::floor(b),size<0?INFINITY:size);
  if(std::isnan(lp)||lp>0||(!logp&&p<0))return std::numeric_limits<double>::quiet_NaN();
  if(std::isnan(evaluate(false,lo,parameter,a,b,size,true,true)))return std::numeric_limits<double>::quiet_NaN();
  if(lo==0 && ((size<0 && hi==INFINITY)||(size>=0 && hi==size)))
    return special::discrete_quantile(special::discrete_log_tails(p,lower,logp),0.,
      size<0?(parameter==0?0.:special::kPosInf):size,
      [=](double x){return size<0?distributions::pois_tails(x,parameter):distributions::binom_tails(x,size,parameter);},p,lower,logp,fuzz);
  if(size<0 && parameter==0 && !std::isfinite(hi))return 0;
  if(lp==-INFINITY)return lower?lo:hi;if(lp==0)return lower?hi:lo;
  if(parameter==0 || (size>=0 && parameter==1))return parameter==0?0:size;
  const double offset=special::probability_minus_half(p,true,logp);
  double target=std::abs(offset)<.25?2*std::atanh(2*offset):lp-special::log1mexp(lp);
  if(!lower)target=-target;
  // Expand from the retained lower bound; a remote finite design endpoint
  // need not force likelihood-ratio walks far from the conditional mass.
  const double found=special::discrete_search(lo,special::kPosInf,[&](double q) {
    if(fuzz) {
      if(q>=hi)return 1;
      return special::discrete_reached(evaluate(true,q,parameter,a,b,size,lower,logp),p,lower,logp);
    }
    if(q<lo)return 0;
    if(q>=hi)return 1;
    if(size>=0 && parameter==.5 && lo+hi==size && 2*q+1==size)return int(target<=0);
    const auto left=probability_mass(parameter,below,q,size),right=probability_mass(parameter,q,hi,size);
    if(!left.ok || !right.ok)return -1;
    const double odds=probability_log_weight(left.mode,right.mode,parameter,size)+left.logsum-right.logsum;
    return std::isnan(odds)?-1:int(odds>=target);
  });
  if(!fuzz) return found;
  return special::discrete_nearest(found,p,lower,logp,[&](double x) {
    return x>=hi?(lower?(logp?0.:1.):(logp?-INFINITY:0.)):evaluate(true,x,parameter,a,b,size,lower,logp);
  });
}
} }
