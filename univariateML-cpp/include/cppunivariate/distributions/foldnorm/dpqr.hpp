#pragma once
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
namespace cppunivariate {
namespace foldnorm_detail {
inline bool valid(double mu, double sigma) {
  return std::isfinite(mu) && mu>=0 && std::isfinite(sigma) && sigma>0;
}
inline double logadd(double a,double b) {
  if (a==special::kNegInf) return b;
  if (b==special::kNegInf) return a;
  const double hi=std::max(a,b);
  return hi+std::log1p(std::exp(std::min(a,b)-hi));
}
inline double log1mexp(double a) {
  return a < -0.6931471805599453 ? std::log1p(-std::exp(a)) : std::log(-std::expm1(a));
}
// Normal upper tail, with a Mills expansion where erfc underflows.
inline double logupper(double z) {
  if (z<26) return std::log(0.5*std::erfc(z/std::sqrt(2.0)));
  if (!std::isfinite(z)) return special::kNegInf;
  const double t=1/(z*z);
  double sum=1,term=1;
  for (int k=1;k<18;++k) { term*=-(2*k-1)*t; sum+=term; }
  return -0.5*z*z-std::log(z)-0.9189385332046727+std::log(sum);
}
// Two-word log tail at h=x/sigma, m=mu/sigma, and its slope in h.
struct LogTail { special::two_word::Number value; double slope; };
inline special::two_word::Number log_upper(special::two_word::Number z) {
  namespace tw=special::two_word;
  const bool flip=z.high<0;
  if(flip) z=tw::negative(z);
  const auto v=tw::normal_upper_tail(z.high);
  const auto l=tw::add(v.log,{-v.hazard*z.low,0});
  return flip ? tw::log1mexp(l) : l;
}
inline double density_ratio(double z,double log_tail) {
  return std::exp(-.5*z*z-.9189385332046727-log_tail);
}
inline LogTail log_tail(special::two_word::Number h,double mu,double sigma,bool lower) {
  namespace tw=special::two_word;
  const auto m=tw::divide({mu,0},{sigma,0});
  const auto below=tw::add(h,tw::negative(m)), above=tw::add(h,m);
  tw::Number value;
  if(!lower) {
    const auto a=log_upper(below), b=log_upper(above);
    value=tw::add(a,tw::log1p(tw::exp(tw::add(b,tw::negative(a)))));
  } else if(below.high<=0) {
    const auto a=log_upper(tw::negative(below)), b=log_upper(above);
    value=tw::add(a,tw::log1mexp(tw::add(b,tw::negative(a))));
  } else value=tw::log1mexp(log_tail(h,mu,sigma,false).value);
  const double slope=density_ratio(below.high,value.high)+density_ratio(above.high,value.high);
  return {value,lower?slope:-slope};
}
// F(h) = h*sqrt(2/pi)*exp(-m^2/2)*(1+excess), h*(1+m)<=0.1: the excess of
// the mean of exp(-u^2/2)*cosh(m*u) over [-h,h], from its Taylor series.
inline double central_excess(double h,double m) {
  // Terms t_n = He_n(m)*h^n/n!, whose generating function is exp(m*h-h^2/2).
  double total=0,older=1,old=m*h;
  for(int k=1;k<=6;++k) {
    const double even=(m*h*old-h*h*older)/(2*k);
    total+=even/(2*k+1);
    older=even;
    old=(m*h*even-h*h*old)/(2*k+1);
  }
  return total;
}
}
namespace distributions {
inline double dfoldnorm(double x,double mu,double sigma,bool log=false) {
  if (!foldnorm_detail::valid(mu,sigma) || std::isnan(x)) return special::kNaN;
  if (x<0 || !std::isfinite(x)) return log ? special::kNegInf : 0;
  const double z=(x-mu)/sigma;
  const double ld=-std::log(sigma)-0.9189385332046727-0.5*z*z+
    (x==0 || mu==0 ? std::log(2.0) : std::log1p(std::exp(-2*(x/sigma)*(mu/sigma))));
  return log ? ld : std::exp(ld);
}
inline double pfoldnorm(double q,double mu,double sigma,bool lower_tail=true,bool log_p=false) {
  if (!foldnorm_detail::valid(mu,sigma) || std::isnan(q)) return special::kNaN;
  if (q<=0) return log_p ? (lower_tail ? special::kNegInf : 0) : (lower_tail ? 0 : 1);
  if (!std::isfinite(q)) return log_p ? (lower_tail ? 0 : special::kNegInf) : (lower_tail ? 1 : 0);
  const double h=q/sigma,m=mu/sigma,zlo=(q-mu)/sigma,zhi=h+m;
  double lp;
  if (lower_tail) {
    if (h*(1+m)<0.1) {
      // Eight-point Gauss-Legendre integral on [-h,h], factored at its midpoint.
      const double nodes[4]={.1834346424956498,.525532409916329,.7966664774136267,.9602898564975363};
      const double weights[4]={.362683783378362,.3137066458778873,.2223810344533745,.1012285362903763};
      double s=0;
      for (int k=0;k<4;++k) { const double u=h*nodes[k]; s+=weights[k]*std::exp(-.5*u*u)*2*std::cosh(m*u); }
      lp=std::log(q)-std::log(sigma)-.5*m*m-.9189385332046727+std::log(s);
    } else if (q<=mu) {
      const double a=foldnorm_detail::logupper(-zlo),b=foldnorm_detail::logupper(zhi);
      // When both log tails round to the same huge magnitude, retain
      // their leading log ratio rather than subtracting identical doubles.
      const double difference=b==a ? -2*m*h : b-a;
      lp=a==special::kNegInf ? a : a+foldnorm_detail::log1mexp(difference);
    } else {
      const double u=foldnorm_detail::logadd(foldnorm_detail::logupper(zlo),foldnorm_detail::logupper(zhi));
      lp=foldnorm_detail::log1mexp(std::min(0.0,u));
    }
  } else {
    lp=foldnorm_detail::logadd(foldnorm_detail::logupper(zlo),foldnorm_detail::logupper(zhi));
    // A large tail's logarithm can be tiny even though its probability
    // rounds to one. Complement the directly computed small log tail.
    if (lp>-.6931471805599453)
      lp=foldnorm_detail::log1mexp(pfoldnorm(q,mu,sigma,true,true));
  }
  return log_p ? lp : std::exp(lp);
}
inline double qfoldnorm(double p,double mu,double sigma,bool lower_tail=true,bool log_p=false) {
  if (!foldnorm_detail::valid(mu,sigma) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  double lp=log_p ? p : std::log(p);
  if (lp==special::kNegInf) return lower_tail ? 0 : special::kPosInf;
  if (lp==0) return lower_tail ? special::kPosInf : 0;
  // Always invert the smaller tail, preserving log probabilities.
  const bool flipped=lp>-.6931471805599453;
  if (flipped) { lp=log_p ? foldnorm_detail::log1mexp(lp) : std::log1p(-p); lower_tail=!lower_tail; }
  namespace tw=special::two_word;
  const auto target=tw::log_probability(p,flipped,log_p);
  const double m=mu/sigma;
  if (lower_tail && m<1e100) {
    // Near zero the law is almost uniform; iterate on its small excess.
    const auto leading=tw::add(tw::add(target,{0.22579135264472744,-6.4622584878775846e-18}),
        tw::scaled(tw::multiply(tw::divide({mu,0},{sigma,0}),tw::divide({mu,0},{sigma,0})),-1));
    double h=std::exp(leading.high), excess=0;
    if (h*(1+m)<0.1) {
      for (int k=0;k<20;++k) {
        const double next=foldnorm_detail::central_excess(h,m);
        h=std::exp(leading.high)/(1+next);
        const bool settled=std::abs(next-excess)<1e-17;
        excess=next;
        if (settled) break;
      }
      return tw::shifted_power(0,sigma,tw::add(leading,tw::negative(tw::log1p({excess,0}))),1);
    }
  }
  double lo=0,hi=std::max(mu,sigma);
  while (lower_tail ? pfoldnorm(hi,mu,sigma,true,true)<lp : pfoldnorm(hi,mu,sigma,false,true)>lp) {
    const double largest=std::numeric_limits<double>::max();
    if (hi==largest) return special::kPosInf;
    hi=hi>largest/2 ? largest : hi*2;
  }
  bool polish=std::isfinite(m) && m<1e100;
  for (int k=0;k<2200;++k) {
    const double mid=lo+(hi-lo)*.5;
    if (mid==lo || mid==hi) break;
    if (polish && hi-lo<=1e-5*std::min(sigma,mid)) {
      // Newton on the two-word log tail, kept near the bracket.
      polish=false;
      auto h=tw::divide({mid,0},{sigma,0});
      const double limit=2*(hi-lo)/sigma;
      double last=limit;
      for (int j=0;j<6 && last<=limit;++j) {
        const auto v=foldnorm_detail::log_tail(h,mu,sigma,lower_tail);
        const double step=-tw::add(v.value,tw::negative(target)).high/v.slope;
        if (!(std::abs(step)<=limit)) break;
        h=tw::add(h,{step,0});
        if (std::abs(step)<=1e-9*std::min(1.0,h.high)) return tw::affine(0,sigma,h);
        last=std::abs(step);
      }
    }
    const double v=pfoldnorm(mid,mu,sigma,lower_tail,true);
    if (lower_tail ? v<lp : v>lp) lo=mid; else hi=mid;
  }
  return lo+(hi-lo)*.5;
}
template <typename Rng>
inline double rfoldnorm(Rng &rng,double mu,double sigma) {
  if (!foldnorm_detail::valid(mu,sigma)) return special::kNaN;
  return std::abs(mu+sigma*rng.rnorm());
}
}
}
