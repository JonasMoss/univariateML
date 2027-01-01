#pragma once
#include "../../core/libm.hpp"
#include "../../special/tails.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate { namespace distributions {
inline double ddlaplace(double x,double location,double scale,bool log=false){
 if(!(scale>0&&scale<1)||!std::isfinite(location)||location!=std::floor(location))return std::numeric_limits<double>::quiet_NaN();
 if(std::isnan(x))return x;
 const double delta=x-location;
 const double tail=std::isfinite(x)&&!std::isfinite(delta)
     ? (std::abs(x*0.5-location*0.5)*std::log(scale))*2
     : std::abs(delta)*std::log(scale);
 double v=x!=std::floor(x)?-INFINITY:std::log1p(-scale)-std::log1p(scale)+tail;return log?v:std::exp(v);
}
inline double pdlaplace(double q,double location,double scale,bool lower_tail=true,bool log_p=false){
 if(!(scale>0&&scale<1)||!std::isfinite(location)||location!=std::floor(location))return std::numeric_limits<double>::quiet_NaN();
 double z=std::floor(q-location),l=-z*std::log(scale)-std::log1p(scale),u=(z+1)*std::log(scale)-std::log1p(scale);
 // Here the lost lattice unit is below binary64 resolution. Scale the
 // half-distance before restoring its factor of two, retaining finite logs.
 if(std::isfinite(q)&&!std::isfinite(z)) {
   const double tail=((q*0.5-location*0.5)*std::log(scale))*2;
   l=-tail-std::log1p(scale);u=tail-std::log1p(scale);
 }
 // The smaller tail is a power over 1+scale. Its logarithm is needed only
 // once that power leaves the normal range.
 const bool small_lower=z<0;
 const double small=std::isfinite(z)?libm::pow(scale,small_lower?-z:z+1)/(1+scale):0;
 if(std::isnormal(small))return special::small_tail_probability(small,small_lower,lower_tail,log_p);
 return special::tail_probability(special::tails_from_log(small_lower?l:u,small_lower),lower_tail,log_p);
}
inline double qdlaplace(double p,double location,double scale,bool lower_tail=true,bool log_p=false){
 double lp=log_p?p:std::log(p);
 if(std::isnan(lp)||lp>0||(!log_p&&p<0)||!(scale>0&&scale<1)||!std::isfinite(location)||location!=std::floor(location))return std::numeric_limits<double>::quiet_NaN();
 if(lp==-INFINITY)return lower_tail?-INFINITY:INFINITY;if(lp==0)return lower_tail?INFINITY:-INFINITY;
 const double found=special::discrete_signed_search(location,1,[&](double q) {
    return special::discrete_reached(pdlaplace(q,location,scale,lower_tail,log_p),p,lower_tail,log_p);
 });
 return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return pdlaplace(x,location,scale,lower_tail,log_p);});
}
// Preserve the established inverse-sampler stream, independently of quantile fuzz.
inline double dlaplace_sampling_quantile(double p,double location,double scale,bool lower_tail=true,bool log_p=false){
 double lp=log_p?p:std::log(p);
 if(std::isnan(lp)||lp>0||(!log_p&&p<0)||!(scale>0&&scale<1)||!std::isfinite(location)||location!=std::floor(location))return std::numeric_limits<double>::quiet_NaN();
 if(lp==-INFINITY)return lower_tail?-INFINITY:INFINITY;if(lp==0)return lower_tail?INFINITY:-INFINITY;
 return special::discrete_signed_search(location,1,[&](double q) {
   if (std::abs(q)>9007199254740992.0) {
     const double f=pdlaplace(q,location,scale,lower_tail,log_p);
     return special::discrete_reached(f,p,lower_tail,log_p,false);
   }
   const double v=pdlaplace(q,location,scale,lower_tail,true);
   return special::discrete_reached(v,lp,lower_tail,true,false);
 });
}
template<typename Rng> inline double rdlaplace(Rng &rng,double location,double scale){return dlaplace_sampling_quantile(rng.runif(0,1),location,scale);}
} }
