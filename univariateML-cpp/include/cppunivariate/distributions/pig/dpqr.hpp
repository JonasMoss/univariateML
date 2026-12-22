// Stable PIG log masses and tail probabilities.
#pragma once
#include <map>
#include <array>
#include <cmath>
#include <limits>
#include <vector>
#include "../../special/special.hpp"
#include "../../special/compensated_log.hpp"
namespace cppunivariate {
namespace pig_detail {
// Large-order K expansion: E[exp(-c/T)], T~Gamma(x-1/2).
// Taylor remainder is bounded by the next absolute term, provided j<x-1/2.
inline double asympt_series(double x,double c) {
  double term=1,total=1;
  for(int j=1;j<200;++j) {
    term*=-(c/(x-.5-j))/j;
    total+=term;
    if(std::abs(term)<2e-16*std::abs(total)) break;
  }
  return total;
}
inline double log_a(double mean,double shape) {
  return -special::log1p_product(shape/mean/2,1/mean);
}
inline bool use_asympt(double x,double mean,double shape) {
  const double c=shape*.5+(shape/mean)*(shape/mean)*.25;
  return x>100000 && c<x*.25;
}
inline double asympt_mass(double x,double mean,double shape) {
  const double la=log_a(mean,shape), c=shape*.5+(shape/mean)*(shape/mean)*.25;
  return .5*(std::log(shape)-std::log(2*3.14159265358979323846))+shape/mean-.5*la
    +x*la+special::log_gamma_ratio(x,-.5,1)+std::log(asympt_series(x,c));
}
// Sum the Bessel inverse-gamma Taylor expansion through Euler's beta
// integral. The next absolute Taylor term bounds the integrated error.
inline double integral_upper(double n,double mean,double shape) {
  const double la=log_a(mean,shape), gap=-std::expm1(la), A=std::exp(la);
  const double c=shape*.5+(shape/mean)*(shape/mean)*.25;
  if(!(n>100000 && c<n*.25 && gap>0)) return special::kNaN;
  std::vector<double> coefficients{1};double term=1,next=0;
  for(int j=1;j<200;++j) {
    next=-term*(c/(n-.5-j))/j;
    if(std::abs(next)<2e-16) break;
    coefficients.push_back(next);term=next;
  }
  if(std::abs(next)>=2e-16) return special::kNaN;
  const double delta=n*gap/A;
  if(!std::isfinite(delta)) return special::kNaN;
  const double end=80+std::abs(std::log(std::min(delta,1.0))), last=std::log1p(end/delta);
  const auto value=[&](double w) {
    const double v=delta*std::expm1(w), h=gap/(gap-A*std::expm1(-v/n));
    double polynomial=0;
    for(auto it=coefficients.rbegin();it!=coefficients.rend();++it) polynomial=polynomial*h+*it;
    return std::exp(w-v)*std::pow(h,1.5)*polynomial;
  };
  struct Panel {double a,b;int depth;};
  std::vector<Panel> stack{{0,last,0}};
  double integral=0,error=0;
  int work=0;
  while(!stack.empty() && work++<1000000) {
    const auto p=stack.back();stack.pop_back();
    const double width=p.b-p.a, va=delta*std::expm1(p.a), vb=delta*std::expm1(p.b);
    const double H=gap-A*std::expm1(-va/n), hb=gap/(gap-A*std::expm1(-vb/n));
    const double vp=delta*std::exp(p.b), u=vp/n, t=A*std::exp(-va/n)/H;
    const double d1=t*u,d2=t*(u+u*u),d3=t*(u+3*u*u+u*u*u),d4=t*(u+7*u*u+6*u*u*u+u*u*u*u);
    const double q1=d1,q2=d2+d1*d1,q3=d3+3*d2*d1+2*d1*d1*d1;
    const double q4=d4+4*d3*d1+3*d2*d2+12*d2*d1*d1+6*std::pow(d1,4);
    double fourth=0;
    for(std::size_t j=0;j<coefficients.size();++j) {
      const double power=j+1.5,g1=1+vp+power*q1,g2=vp+power*q2,g3=vp+power*q3,g4=vp+power*q4;
      fourth+=std::abs(coefficients[j])*std::exp(p.b-va)*std::pow(gap/H,power)*
        (std::pow(g1,4)+6*g1*g1*g2+3*g2*g2+4*g1*g3+g4);
    }
    const double bound=fourth*std::pow(width,5)/2880;
    const double lower=std::exp(p.a-vb)*std::pow(hb,1.5)*(1-c/(n-1.5));
    if(bound<=2e-13*width*lower) {
      integral+=width*(value(p.a)+4*value((p.a+p.b)/2)+value(p.b))/6;error+=bound;
    } else {
      if(p.depth>=50) return special::kNaN;
      stack.push_back({(p.a+p.b)/2,p.b,p.depth+1});stack.push_back({p.a,(p.a+p.b)/2,p.depth+1});
    }
  }
  if(!stack.empty()) return special::kNaN;
  const double value_integral=delta*integral;
  // h<=1; the omitted v>end contribution is <=exp(-end)*sum|c_j|.
  double absolute=0;for(double coefficient:coefficients) absolute+=std::abs(coefficient);
  if((delta*error+std::exp(-end)*absolute)>value_integral*1e-11) return special::kNaN;
  return .5*(std::log(shape)-std::log(2*3.14159265358979323846))+shape/mean-.5*la+n*la+
    special::log_gamma_ratio(n,-.5,1)-std::log(gap)+std::log(value_integral);
}
inline double asympt_upper(double n,double mean,double shape) {
  const double la=log_a(mean,shape), a=std::exp(la);
  const double c=shape*.5+(shape/mean)*(shape/mean)*.25;
  // When count spacing vanishes, the tail is geometric to relative
  // O(1/(n*(1-A))); use it only below rounding error.
  if(n*(-std::expm1(la))>1e16)
    return asympt_mass(n,mean,shape)-special::log1mexp(la);
  if(la>-.001) return integral_upper(n,mean,shape);
  const double C=mean/std::sqrt(1+2*mean*mean/shape);
  return special::log_series(asympt_mass(n,mean,shape),n,
    [&](double k) {return a*((k-.5)/(k+1))*asympt_series(k+1,c)/asympt_series(k,c);},
    [&](double k) {return a+std::max(C-1.5*a,0.0)/(k+1);});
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
  return normalized(high,std::fma(a.high,b.high,-high)+(a.high*b.low+a.low*b.high));
}
inline Number quotient(Number a,Number b) {
  const double high=a.high/b.high;
  return normalized(high,(std::fma(-high,b.high,a.high)+(a.low-high*b.low))/b.high);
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
      return l::sum(r,(std::fma(-r,r,v.high)+v.low)/(2*r));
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
  if(pig_detail::use_asympt(x,mean,shape)) {
    const double v=pig_detail::asympt_mass(x,mean,shape);
    return log ? v : std::exp(v);
  }
  // The recurrence covers the small-order region.
  if (x >= std::numeric_limits<int>::max()) return std::numeric_limits<double>::quiet_NaN();
  pig_detail::MassStream s(mean,shape);
  while (s.k<x) s.next();
  if (log) return s.log_mass();
  return s.mass(s.term.high,s.exponent).value();
}
}
}

#include "../../special/special.hpp"
#include "../invgauss/dpqr.hpp"
namespace cppunivariate { namespace pig_detail {
constexpr int sum_limit=10000000;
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
// Upper tail from the state at count n; NaN if truncation is not controlled.
inline Tail upper_tail(MassStream& s,double mean,double shape) {
 s.next();
 MassSum sum(s);
 const auto finish=[&] {
  const Scaled v=sum.value(s);
  return Tail{v.log(),v.value(),false};
 };
 if(s.a>.999 && use_asympt(100001,mean,shape) && s.k<=100000) {
   while(s.k<100000) {s.next();sum.add(s);}
   const double rest=integral_upper(100001,mean,shape);
   const Scaled v=sum.value(s);
   return {logadd(v.log(),rest),v.value()+std::exp(rest),false};
 }
 while(s.k<sum_limit) {
  const double bound=s.ratio_bound();
  if(bound<1 && std::scalbn(s.term.high,int(std::max(s.exponent-sum.exponent,-4000.)))*bound
      <=1e-17*sum.total.high*(1-bound)) return finish();
  s.next();sum.add(s);
 }
 // Do not silently return a truncated, uncertified tail.
 return {special::kNaN,special::kNaN,false};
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
 if(pig_detail::use_asympt(n+1,mean,shape))
  return pig_detail::tail_from_log(pig_detail::asympt_upper(n+1,mean,shape),false);
 if(n>=pig_detail::sum_limit) return {special::kNaN,special::kNaN,false};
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
