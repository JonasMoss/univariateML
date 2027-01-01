// Stable PIG log masses and tail probabilities.
#pragma once
#include "../../core/libm.hpp"
#include <map>
#include <array>
#include <cmath>
#include <limits>
#include <vector>
#include "../../special/special.hpp"
#include "../../special/compensated_log.hpp"
#include "../invgauss/dpqr.hpp"
#include "../pois/dpqr.hpp"
namespace cppunivariate {
namespace pig_detail {
// Counts beyond this use the closed forms below instead of the recurrence.
constexpr int recurrence_limit=10000;
// p_x is the integral over log(L) of Pois(x;L) times the inverse Gaussian
// density of L=lambda. Its exponent (x-1/2)*log(L)-L*P-shape/(2*L), with
// P=1+shape/(2*mean^2), has one saddle, of curvature r=hypot(x-1/2,z) for
// z^2=2*shape+(shape/mean)^2.
struct Saddle { double lambda,r; };
inline Saddle mass_saddle(double x,double mean,double shape) {
  const double order=x-.5, ratio=shape/mean, r=std::hypot(order,std::hypot(std::sqrt(2*shape),ratio));
  const double half=.5*order+.5*r; // order+r can overflow
  return {mean>1 ? half/(1+.5*ratio/mean) : mean*(half/(mean+.5*ratio)),r};
}
// log of the inverse Gaussian density of L times L.
inline double log_mixing(double lambda,double mean,double shape) {
  const double offset=std::isfinite(mean) ? (lambda-mean)/mean : -1;
  return .5*(std::log(shape)-std::log(lambda))-.91893853320467274178-(((shape/lambda)*offset)*offset)*.5;
}
// The integrand at the saddle times Debye's expansion for K_(x-1/2)(z), whose
// terms fall like 1/r uniformly in both arguments. The integrand is stationary
// there, so rounding the saddle does not matter as long as Poisson and mixing
// deviances are taken at the rounded value itself. For r>=1e4 the first
// omitted term is below 1e-18.
inline double saddle_log_mass(double x,double mean,double shape) {
  const Saddle at=mass_saddle(x,mean,shape);
  // The mixing law is then a point to binary64 precision.
  if(!std::isfinite(at.r)) return distributions::dpois(x,mean,true);
  const double t2=((x-.5)/at.r)*((x-.5)/at.r), v=1/at.r;
  const double series=v*(-(3-5*t2)/24+v*((81+t2*(-462+t2*385))/1152
      +v*(-(30375+t2*(-369603+t2*(765765-t2*425425)))/414720
      +v*(4465125+t2*(-94121676+t2*(349922430+t2*(-446185740+t2*185910725))))/39813120)));
  return distributions::dpois(x,at.lambda,true)+log_mixing(at.lambda,mean,shape)
      +.91893853320467274178-.5*std::log(at.r)+std::log1p(series);
}
inline double logadd(double a, double b) {
  const double m = a > b ? a : b;
  if (!std::isfinite(m)) return m;
  return m + std::log1p(std::exp((a > b ? b : a) - m));
}
typedef special::compensated_log::Number Number;
// Two-word steps for the recurrence and sums, with relative error O(2^-104).
// Each result is renormalized: rounding drifts one way over long products,
// and readers of the high word alone rely on a low word below one ulp.
inline Number normalized(double high,double low) {
  const double sum=high+low;
  return {sum,low-(sum-high)};
}
inline Number product(Number a,Number b) {
  const double high=a.high*b.high;
  return normalized(high,libm::fma(a.high,b.high,-high)+(a.high*b.low+a.low*b.high));
}
inline Number quotient(Number a,Number b) {
  const double high=a.high/b.high;
  return normalized(high,(libm::fma(-high,b.high,a.high)+(a.low-high*b.low))/b.high);
}
inline Number total_of(Number a,Number b) {
  const double high=a.high+b.high, shift=high-a.high;
  return normalized(high,((a.high-(high-shift))+(b.high-shift))+(a.low+b.low));
}
// m*2^e, for masses far outside the binary64 range.
struct Scaled {
  double m,e;
  double value() const {return std::abs(e)<4000 ? std::scalbn(m,int(e)) : e<0 ? 0 : special::kPosInf;}
  double log() const {
    const double v=value();
    if(std::isnormal(v)) return std::log(v);
    return std::log(m)+e*.69314718055994530942;
  }
};
// Masses by the ratio recurrence p_k=p_{k-1}*C*g_k, g_1=1,
//   g_k=((A/C)*(k-3/2)+1/((k-1)*g_{k-1}))/k,
// with t=sqrt(shape/2)/mean, A=1/(1+t^2), C=sqrt(shape/2)/sqrt(1+t^2) and
// log(p_0)=-2*sqrt(shape/2)/(t+sqrt(1+t^2)). Every term is positive. The
// products run over k factors, so a one-word A or C would lose k/2 ulps:
// carry two words. t=0 is the infinite-mean face.
struct MassStream {
  Number log_zero,rate,g{1,0},term{1,0};
  double a,c,zero;            // A, C, and p_0*2^-zero_exponent
  double zero_exponent;
  Number factor;              // C*2^-factor_exponent
  int factor_exponent=0;
  double exponent=0;          // p_k=p_0*term*2^exponent
  int k=0;
  MassStream(double mean,double shape) {
    namespace l=special::compensated_log;
    const auto root=[](Number v) {
      const double r=std::sqrt(v.high);
      return l::sum(r,(libm::fma(-r,r,v.high)+v.low)/(2*r));
    };
    // sqrt(shape/2); scaling keeps the low word of a tiny shape representable.
    const Number one{1,0}, r0=root({shape<1 ? shape*0x1p401 : shape*.5,0});
    const double back=shape<1 ? 0x1p-201 : 1;
    const Number s{r0.high*back,r0.low*back};
    const Number t=std::isinf(mean) ? Number{0,0} : l::divide(s,{mean,0});
    Number C;
    if(t.high<=1) {
      const Number h=root(l::add(one,l::multiply(t,t)));
      C=l::divide(s,h);
      rate=l::divide(one,l::multiply(s,h));
      log_zero=l::divide(l::multiply({-2,0},s),l::add(t,h));
      a=1/(1+t.high*t.high);
    } else {
      const Number v=l::divide({mean,0},s), h=root(l::add(one,l::multiply(v,v)));
      C=l::divide({mean,0},h);
      rate=l::divide(v,l::multiply(s,h));
      log_zero=l::divide({-2*mean,0},l::add(one,h));
      a=v.high*v.high/(1+v.high*v.high);
    }
    c=C.high;
    if(!(c>1e-100 && c<1e100)) std::frexp(c,&factor_exponent);
    factor={std::scalbn(C.high,-factor_exponent),std::scalbn(C.low,-factor_exponent)};
    if(!(log_zero.high>-1e15)) {
      // Rounding of log(p_0) already exceeds every fractional exponent.
      zero_exponent=log_zero.high/.69314718055994530942;
      zero=1;
      return;
    }
    zero_exponent=std::floor(log_zero.high/.69314718055994530942+.5);
    const Number r=l::add(log_zero,l::negative(l::multiply(l::log_two(),{zero_exponent,0})));
    zero=std::exp(r.high)*(1+r.low);
  }
  void next() {
    ++k;
    const double dk=k;
    if(k>1) g=quotient(total_of(product(rate,{dk-1.5,0}),
        quotient({1,0},product(g,{dk-1,0}))),{dk,0});
    term=product(term,product(factor,g));
    exponent+=factor_exponent;
    // One factor can reach 2^540, so remove the whole exponent at once.
    if(term.high>0x1p400 || term.high<0x1p-400) {
      const int by=std::ilogb(term.high);
      term={std::scalbn(term.high,-by),std::scalbn(term.low,-by)};
      exponent+=by;
    }
  }
  Scaled mass(double relative,double at) const {return {zero*relative,zero_exponent+at};}
  double log_mass() const {return k==0 ? log_zero.high : mass(term.high,exponent).log();}
  // p_{j+1}/p_j<=A+max(C-1.5*A,0)/(k+1) for every j>=k>=1.
  double ratio_bound() const {return a+std::max(c-1.5*a,0.)/(k+1.);}
};
inline std::vector<double> log_masses(int maxk, double mean, double shape) {
  std::vector<double> out(static_cast<std::size_t>(maxk) + 1);
  MassStream s(mean,shape);
  out[0]=s.log_mass();
  for (int k=1; k<=maxk; ++k) {s.next();out[k]=s.log_mass();}
  return out;
}
}
namespace distributions {
inline double dpig(double x, double mean, double shape, bool log) {
  if (!(mean > 0 && shape >= 0) || !std::isfinite(shape) || std::isnan(x))
    return std::numeric_limits<double>::quiet_NaN();
  if (!std::isfinite(x) || x < 0 || x != std::floor(x))
    return log ? -std::numeric_limits<double>::infinity() : 0;
  // As shape tends to zero, all probability concentrates at zero.
  if (shape == 0) return x == 0 ? (log ? 0 : 1) :
      (log ? -std::numeric_limits<double>::infinity() : 0);
  if(x>pig_detail::recurrence_limit) {
    const double v=pig_detail::saddle_log_mass(x,mean,shape);
    return log ? v : std::exp(v);
  }
  pig_detail::MassStream s(mean,shape);
  while (s.k<x) s.next();
  if (log) return s.log_mass();
  return s.mass(s.term.high,s.exponent).value();
}
}
}

namespace cppunivariate { namespace pig_detail {
// One tail on both scales, always the smaller one except for the atom at zero.
struct Tail {
 double log,natural;
 bool lower;
 double probability(bool lower_tail,bool log_p) const {
  if(lower_tail==lower) return log_p ? log : natural;
  if(natural>.5) return log_p ? special::log1mexp(log) : -std::expm1(log);
  return log_p ? std::log1p(-natural) : 1-natural;
 }
};
inline Tail tail_from_log(double value,bool lower) {return {value,std::exp(value),lower};}
// Sum of consecutive masses relative to p_0*2^exponent.
struct MassSum {
 Number total;
 double exponent;
 explicit MassSum(const MassStream& s):total(s.term),exponent(s.exponent) {}
 void add(const MassStream& s) {
  auto term=s.term;
  if(s.exponent>exponent) {
   const int by=int(std::min(s.exponent-exponent,4000.));
   total={std::scalbn(total.high,-by),std::scalbn(total.low,-by)};
   exponent=s.exponent;
  } else if(s.exponent<exponent) {
   const int by=int(std::max(s.exponent-exponent,-4000.));
   term={std::scalbn(term.high,by),std::scalbn(term.low,by)};
  }
  total=total_of(total,term);
 }
 Scaled value(const MassStream& s) const {return s.mass(total.high,exponent);}
 // One minus the sum, which the caller knows to be of order one.
 Number complement(const MassStream& s) const {
  namespace l=special::compensated_log;
  const double power=std::ceil(s.log_zero.high/.69314718055994530942);
  const Number rest=l::add(s.log_zero,l::negative(l::multiply(l::log_two(),{power,0})));
  const Number sum=l::multiply(l::exponential_negative(rest.high>0 ? Number{0,0} : rest),total);
  const int by=int(power+exponent);
  return l::add({1,0},{-std::scalbn(sum.high,by),-std::scalbn(sum.low,by)});
 }
};
// One tail at a large count n. X<=n exactly when L<G for G~Gamma(n+1), whose
// density at g is Pois(n;g), so integrate that times the inverse Gaussian tail
// at g. When the mixing law is the narrower factor, integrate its density times
// the Poisson tail at n. In log g both factors are log-concave: the terms have
// one peak and a geometric remainder on each side. The equally spaced sum is
// taken over binary64 multiples of a power of two: rounded nodes would shift
// the integrand by about sqrt(n) ulps. A spacing of 0.7 widths leaves an
// error near exp(-2*pi^2/0.7^2)<1e-17.
inline double large_log_tail(double n,double mean,double shape,bool lower) {
 const Saddle at=mass_saddle(n,mean,shape);
 const bool narrow=shape/mean>n;
 const auto value=[&](double g) {
  return narrow ? log_mixing(g,mean,shape)-std::log(g)+distributions::ppois(n,g,lower,true)
                : distributions::dpois(n,g,true)+distributions::pinvgauss(g,mean,shape,lower,true);
 };
 // The peak lies between the peaks of the density alone and of the mass.
 const double alone=narrow ? mean : n;
 double lo=std::min(alone,at.lambda), hi=std::max(alone,at.lambda);
 const double width=1/std::sqrt(at.r); // of the integrand in log g
 if(!(lo>0) || !std::isfinite(2*hi) || !(width>0)) return special::kNaN;
 lo=std::max(.5*lo,lo-lo*width);hi+=std::min(hi,hi*width);
 for(int i=0;i<400 && hi-lo>width*lo;++i) {
  const double third=hi<2*lo ? (hi-lo)/3 : 0, factor=third>0 ? 1 : std::cbrt(hi/lo);
  const double a=lo*factor+third, b=hi/factor-third;
  if(value(a)<value(b)) lo=a; else hi=b;
 }
 const double peak=.5*lo+.5*hi, top=value(peak);
 // Rounding noise in the terms would swamp a sum this far out, where its
 // saddle approximation is exact to a relative 1/|top|.
 if(top<-1e12) return top+std::log(peak*width)+.91893853320467274178;
 int exponent=0;std::frexp(.7*peak*width,&exponent);
 const double step=std::scalbn(1.0,exponent-1), origin=std::floor(peak/step);
 if(!(origin<4503599627370496.0)) return special::kNaN;
 const double base=value(origin*step);
 double sum=1;
 for(const int direction:{-1,1}) {
  double last=1;
  for(int j=1;;++j) {
   const double index=origin+direction*double(j);
   if(index<=0) break;
   const double term=std::exp(value(index*step)-base), ratio=term/last;
   if(std::isnan(term) || j==1000000) return special::kNaN;
   sum+=term;last=term;
   if(term==0 || (ratio<1 && term*ratio<1e-17*sum*(1-ratio))) break;
  }
 }
 return base+std::log(sum)+std::log(step);
}
inline Tail large_tail(double n,double mean,double shape) {
 // Mass ratios tend to A. Where they agree with it, the upper tail is
 // geometric to a relative 1/(n*(1-A)).
 const double la=-special::log1p_product(shape/mean/2,1/mean), gap=-std::expm1(la);
 const Saddle at=mass_saddle(n+1,mean,shape);
 if(n*gap>1e16 && (at.r/n-1)*n<1e-3)
  return tail_from_log(saddle_log_mass(n+1,mean,shape)-std::log(gap),false);
 // A mixing law this narrow moves the Poisson log tail by a relative
 // mean*max(n,mean)/shape.
 const auto limit=[](double lower,double upper) {return lower<upper ? tail_from_log(lower,true) : tail_from_log(upper,false);};
 if(std::max(n,mean)<1e-13*(shape/mean))
  return limit(distributions::ppois(n,mean,true,true),distributions::ppois(n,mean,false,true));
 // Conversely Poisson noise moves the mixing log tail by a relative shape/mean^2
 // or shape/n^2. At such counts the sum below would run out of binary64 nodes.
 if(n>1e29 && gap<1e-12 && shape/n/n<1e-12)
  return limit(distributions::pinvgauss(n,mean,shape,true,true),distributions::pinvgauss(n,mean,shape,false,true));
 // The law is skewed to the right, so its median lies below its mean.
 if(n<mean) {
  const double lower=large_log_tail(n,mean,shape,true);
  if(!(lower>-.69314718055994530942)) return tail_from_log(lower,true);
 }
 return tail_from_log(large_log_tail(n,mean,shape,false),false);
}
// Upper tail from the state at count n.
inline Tail upper_tail(MassStream& s,double mean,double shape) {
 s.next();
 MassSum sum(s);
 while(s.k<=recurrence_limit) {
  const double bound=s.ratio_bound();
  if(bound<1 && std::scalbn(s.term.high,int(std::max(s.exponent-sum.exponent,-4000.)))*bound
      <=1e-17*sum.total.high*(1-bound)) {
   const Scaled v=sum.value(s);
   return {v.log(),v.value(),false};
  }
  s.next();sum.add(s);
 }
 const Scaled v=sum.value(s);
 const double rest=large_tail(s.k,mean,shape).probability(false,true);
 return {logadd(v.log(),rest),v.value()+std::exp(rest),false};
}
inline Tail body_tail(int n,double mean,double shape) {
 MassStream s(mean,shape);
 if(n==0) return {s.log_zero.high,s.mass(1,0).value(),true};
 MassSum sum(s);
 while(s.k<n) {s.next();sum.add(s);}
 const Scaled lower=sum.value(s);
 const double natural=lower.value();
 if(natural<=.5) return {lower.log(),natural,true};
 // A finite prefix has no truncation remainder. Two words per operation keep
 // its absolute error below 1e-31 per term, so the complement of the two-word
 // prefix is accurate until the opposite tail is small.
 const Number complement=sum.complement(s);
 if(complement.high>1e-8) return {std::log(complement.high),complement.high,false};
 return upper_tail(s,mean,shape);
}
} namespace distributions {
inline pig_detail::Tail pig_tail(double n,double mean,double shape) {
 if(n>pig_detail::recurrence_limit) return pig_detail::large_tail(n,mean,shape);
 return pig_detail::body_tail(static_cast<int>(n),mean,shape);
}
inline double pig_probability_uncached(double q,double mean,double shape,bool lower_tail,bool log_p) {
 if(!(mean>0 && shape>=0) || !std::isfinite(mean) || !std::isfinite(shape) || std::isnan(q)) return std::numeric_limits<double>::quiet_NaN();
 if(q<0 || q==special::kPosInf || shape==0) {
  const bool zero=(q<0)==lower_tail;
  return log_p ? (zero ? special::kNegInf : 0.) : (zero ? 0. : 1.);
 }
 return pig_tail(std::floor(q),mean,shape).probability(lower_tail,log_p);
}
inline double ppig(double q,double mean,double shape,bool lower_tail,bool log_p) {
 if(!(mean>0 && shape>0) || !std::isfinite(mean) || !std::isfinite(shape) ||
    !std::isfinite(q) || q<0) return pig_probability_uncached(q,mean,shape,lower_tail,log_p);
 // Repeated inversion nodes share exactly the same tail on both scales.
 // Bound memory independently of the number of calls; eviction affects speed only.
 static thread_local std::map<std::array<double,3>,pig_detail::Tail> cached;
 const std::array<double,3> key{{std::floor(q),mean,shape}};
 auto found=cached.find(key);
 if(found==cached.end()) {
  const auto tail=pig_tail(key[0],mean,shape);
  if(std::isnan(tail.log)) return tail.log;
  if(cached.size()>=4096) cached.clear();
  found=cached.emplace(key,tail).first;
 }
 return found->second.probability(lower_tail,log_p);
}

inline double qpig(double p,double mean,double shape,bool lower_tail,bool log_p) {
 if(!(mean>0 && shape>=0) || !std::isfinite(mean) || !std::isfinite(shape) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return std::numeric_limits<double>::quiet_NaN();
 if(shape==0) return 0;
 const auto target=special::discrete_log_tails(p,lower_tail,log_p);
 if(!target.valid) return special::kNaN;
 if(target.lower==special::kNegInf) return 0;
 if(target.upper==special::kNegInf) return special::kPosInf;
 // Compare on the supplied tail and scale, where ppig is most accurate.
 const double found=special::discrete_search(0,special::kPosInf,[&](double x) {
   return special::discrete_reached(ppig(x,mean,shape,lower_tail,log_p),p,lower_tail,log_p);
 });
 return special::discrete_nearest(found,p,lower_tail,log_p,[&](double x) {return ppig(x,mean,shape,lower_tail,log_p);});
}
template <typename Rng> inline double rpig(Rng &rng,double mean,double shape) {
 if(!(mean>0 && shape>=0) || !std::isfinite(mean) || !std::isfinite(shape)) return std::numeric_limits<double>::quiet_NaN();
 if(shape==0) return 0;
 return rng.rpois(rinvgauss(rng,mean,shape));
}
} }
