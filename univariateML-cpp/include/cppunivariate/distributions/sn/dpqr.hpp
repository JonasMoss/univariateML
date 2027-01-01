#pragma once
#include "../../core/libm.hpp"
#include "cppunivariate/core/constants.hpp"
#include "../../core/precision.hpp"
#include "../../special/special.hpp"
#include "../../special/normal_mills.hpp"
#include "../../special/tails.hpp"
#include <algorithm>
#include <cmath>
namespace cppunivariate {
namespace sn_detail {
inline bool valid(double xi,double omega,double alpha) {
  return std::isfinite(xi) && std::isfinite(omega) && omega>0 && std::isfinite(alpha);
}
inline double log_complement(double lp) {
  return lp < -std::log(2.0) ? std::log1p(-std::exp(lp)) : std::log(-std::expm1(lp));
}
inline double log_phi_cdf(double t) {
  if(t>0) return std::log1p(-0.5*std::erfc(t/std::sqrt(2.0)));
  if (t>=-10) return std::log(0.5*std::erfc(-t/std::sqrt(2.0)));
  const double v=-t;
  double r=0;
  for (int k=24;k>=1;--k) r=k/(v+r);
  return -0.5*t*t-0.5*std::log(2*cppunivariate::pi)-std::log(v+r);
}
inline double inverse_mills(double t) {
  if(t < -10) {
    double f=0;
    for(int k=24;k>=1;--k) f=k/(-t+f);
    return -t+f;
  }
  return std::exp(-0.5*t*t-0.5*std::log(2*cppunivariate::pi)-log_phi_cdf(t));
}
inline double log_density(double z,double a) {
  return std::log(2.0)-0.5*std::log(2*cppunivariate::pi)-0.5*z*z+log_phi_cdf(a*z);
}
// A tail held as mass*exp(-(u*u+v*v)/2), so that it can underflow late.
struct Tail {
  double mass,u,v;
  double log() const { return (std::log(mass)-(0.5*u)*u)-(0.5*v)*v; }
  // Zero where a factor leaves the normal range.
  double natural() const {
    const double uu=u*u,vv=v*v,square=uu+vv;
    const double low=libm::fma(u,u,-uu)+libm::fma(v,v,-vv)+special::addition_residual(uu,vv,square);
    const double e=std::exp(-0.5*square),value=mass*libm::fma(e,-0.5*low,e);
    return std::isnormal(e) && std::isnormal(value) ? value : 0;
  }
};
// The thin tail F(-h) for h>=0 and a>0. Owen's T gives it as Phi(-h)-2T(h,a),
// which cancels, but also as the positive integral
//   (1/pi) int_a^inf exp(-h^2 (1+x^2)/2)/(1+x^2) dx.
inline Tail thin_tail(double h,double a) {
  constexpr double pi=cppunivariate::pi;
  const double t=a*h;
  const auto kernel=[](double x) { return 1/(1+x*x); };
  if (t<=0.5 && a<=1) {
    // Here Phi(-h)-2T loses less than a factor two.
    const int panels=a>0.5?2:1;
    double sum=0;
    for (int i=0;i<panels;++i) sum+=special::gauss10([&](double x) {
      return std::exp(-0.5*(h*x)*(h*x))*kernel(x); },a*i/panels,a*(i+1)/panels);
    return {(special::normal_mills(h)*0.39894228040143267794-sum/pi),h,0};
  }
  if (t<=0.5) {
    // F(0) minus the central mass, which is at most two thirds of it.
    const double part=special::gauss10([&](double w) {
      const double x=w/a;
      return std::exp(-0.5*x*x)*std::erfc(w*0.70710678118654752440); },0,t);
    return {std::atan2(1.0,a)/pi-0.39894228040143267794*part/a,0,0};
  }
  // With x=a+c*s, c=max(a,1), the exponent beyond x=a is k^2(r*s+s*s/2).
  const double c=std::max(a,1.0),r=a/c,k=h*c,inverse=(1/c)/c;
  if (k*r>1e9) return {1/(pi*c*(inverse+r*r)*r)/k/k,h,t};
  double sum=0;
  for (double x=0;k*k*(r+0.5*x)*x<41;) {
    // Keep each panel well inside the distance to the poles at x=-r+-i/c.
    const double width=std::min({3/(k*k*r),1.5/k,0.75*std::sqrt(inverse+(r+x)*(r+x))});
    sum+=special::gauss10([&](double y) {
      return std::exp(-k*k*(r+0.5*y)*y)/(inverse+(r+y)*(r+y)); },x,x+width);
    x+=width;
  }
  return {sum/(pi*c),h,t};
}
// The upper tail beyond h>=0, 2*Phi(-h)-F(-h), at least half its first term.
inline Tail thick_tail(double h,double a) {
  const Tail thin=thin_tail(h,a);
  const double shared=thin.u==0 && thin.v==0 ? std::exp(0.5*h*h) : std::exp(-(0.5*thin.v)*thin.v);
  return {2*0.39894228040143267794*special::normal_mills(h)-thin.mass*shared,h,0};
}
// F(h) for 0<=h below the median, which is at most 0.68.
inline double central_lower(double h,double a) {
  return std::erf(h/std::sqrt(2.0))+thin_tail(h,a).natural();
}
}
namespace distributions {
inline double dsn(double x,double xi=0,double omega=1,double alpha=0,bool log=false) {
  if (!sn_detail::valid(xi,omega,alpha) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  double z=static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(x)-xi)/omega);
  if (!std::isfinite(z) && std::isfinite(x)) {
    const double scaled = x/omega-xi/omega;
    if (std::isfinite(scaled)) z=scaled;
  }
  if(!std::isfinite(z)) return log ? special::kNegInf : 0;
  const double lp=sn_detail::log_density(z,alpha)-std::log(omega);
  return log ? lp : std::exp(lp);
}
inline double psn(double q,double xi=0,double omega=1,double alpha=0,bool lower_tail=true,bool log_p=false) {
  if (!sn_detail::valid(xi,omega,alpha) || std::isnan(q)) return special::kNaN;
  double z=static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(q)-xi)/omega),a=alpha;
  if (!std::isfinite(z) && std::isfinite(q)) {
    const double scaled = q/omega-xi/omega;
    if (std::isfinite(scaled)) z=scaled;
  }
  if (a<0) { a=-a; z=-z; lower_tail=!lower_tail; }
  if (!std::isfinite(z)) {
    const double lp=((z>0)==lower_tail) ? 0 : special::kNegInf;
    return log_p ? lp : std::exp(lp);
  }
  if (a==0) {
    const double lp=sn_detail::log_phi_cdf(lower_tail ? z : -z);
    return log_p ? lp : std::exp(lp);
  }
  // Evaluate the smaller tail, or one just above 1/2 beside the median.
  if (z>0 && z<0.68) return special::small_tail_probability(sn_detail::central_lower(z,a),true,lower_tail,log_p);
  const auto tail=z<=0 ? sn_detail::thin_tail(-z,a) : sn_detail::thick_tail(z,a);
  const double small=tail.natural();
  if (small>0) return special::small_tail_probability(small,z<=0,lower_tail,log_p);
  return special::tail_probability(special::tails_from_log(tail.log(),z<=0),lower_tail,log_p);
}
inline double qsn(double p,double xi=0,double omega=1,double alpha=0,bool lower_tail=true,bool log_p=false) {
  if (!sn_detail::valid(xi,omega,alpha) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1))) return special::kNaN;
  // Exact symmetric member avoids rounded log-tail splitting at the median.
  if (alpha==0) return xi+omega*special::normal_quantile(p,lower_tail,log_p);
  if(alpha==1 || alpha==-1) {
    const bool direct=alpha==1?lower_tail:!lower_tail;
    const double sign=alpha==1?1:-1;
    if(log_p && direct && std::abs(p+1.3862943611198906)<.01)
      return libm::fma(sign*omega,special::normal_quantile(p/2,true,true),xi);
    if(!log_p) {
      const double displacement=direct?p-.25:.75-p;
      if(std::abs(displacement)<1e-4) {
        const double root=std::sqrt(direct?p:1-p);
        const double offset=displacement/(root+.5);
        const double y=offset*2.5066282746310005024,y2=y*y;
        return libm::fma(sign*omega,y*(1+y2*(1.0/6+y2*7.0/120)),xi);
      }
    }
  }
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (tails.lower==special::kNegInf) return special::kNegInf;
  if (tails.upper==special::kNegInf) return special::kPosInf;
  // Solve for alpha>0. The density is log concave, hence so are both tails,
  // and Newton on a log tail is monotone after at most one step.
  const double a=std::abs(alpha),sign=alpha>0?1:-1;
  const bool small_lower=tails.lower<tails.upper,left=small_lower==(alpha>0);
  const double target=std::min(tails.lower,tails.upper);
  if (a>1e150 && left && target<-std::log(a)-1.1447298858494001741) {
    // F(-h) is G(a*h)/a here, to relative order a^-2. Rescale to an a whose
    // products and reciprocals stay in range.
    const double shift=std::log(a)-230.25850929940456840;
    const double h=-qsn(target+shift,0,1,1e100,true,true)*(1e100/a);
    return special::location_scale_sum(xi,omega,-sign*h,0);
  }
  const double goal=special::smaller_probability(p,small_lower,lower_tail,log_p);
  const double excess=goal-std::atan2(1.0,a)/cppunivariate::pi;
  const bool thin=left && excess<=0;
  // Near z=0 invert the central mass between 0 and z, which keeps relative
  // accuracy in z: F(0) is 1/2-atan(a)/pi, and 1/2 drops out exactly.
  const double central=left && a>1 ? excess : std::atan(a)/cppunivariate::pi+
      special::probability_offset(p,log_p)*(lower_tail==(alpha>0)?1:-1);
  if (std::abs(central)<0.3) {
    double z=central*1.2533141373155002512;
    for (int i=0;i<20 && std::abs(z)<=1 && a*std::abs(z)<=1;++i) {
      const auto density=[&](double t) {
        return 0.39894228040143267794*std::exp(-0.5*t*t)*std::erfc(-a*t*0.70710678118654752440); };
      const double step=(central-special::gauss10(density,0,z))/density(z);
      if (std::abs(step)<=3e-9*std::abs(z))
        return special::location_scale_sum(xi,omega,sign*z,sign*step);
      z+=step;
    }
  }
  if (target<-1e40) {
    // The exponent is the whole log tail here to double precision.
    const double h=std::sqrt(-target)*std::sqrt(2.0);
    return special::location_scale_sum(xi,omega,thin?-sign*(h/std::hypot(1.0,a)):sign*h,0);
  }
  // h is |z|. Thin: F(-h) is about exp(-h^2(1+a^2)/2) far out.
  double h=thin ? special::normal_upper_start(target)/std::hypot(1.0,a) : left ? excess : special::normal_upper_start(target-0.6931471805599453);
  for (int i=0;i<200;++i) {
    // The tail over the density 2*phi(h)*Phi(+-a*h), and the log residual.
    double ratio,error;
    if (left && !thin) {
      const double value=sn_detail::central_lower(h,a);
      ratio=-value*1.2533141373155002512*std::exp(0.5*h*h)/(1-special::normal_upper(a*h<37?a*h:37));
      error=special::log_positive_ratio(value,goal);
    } else {
      const auto tail=thin ? sn_detail::thin_tail(h,a) : sn_detail::thick_tail(h,a);
      const double natural=tail.natural(),t=a*h;
      error=natural>0 && std::isnormal(goal) ? special::log_positive_ratio(natural,goal) : tail.log()-target;
      if (!thin) ratio=tail.mass*1.2533141373155002512/(1-special::normal_upper(t<37?t:37));
      else {
        // Divide by 2*phi(h)*Phi(-t), cancelling the exponentials.
        const double scale=(tail.v==0 ? std::exp(0.5*t*t) : 1)*(tail.u==0 ? std::exp(0.5*h*h) : 1);
        ratio=tail.mass*scale*cppunivariate::pi/special::normal_mills(t);
      }
    }
    const double step=error*ratio,next=std::max(0.0,h+step);
    if (std::isnan(next)) return special::kNaN;
    // Quadratic convergence leaves about error^2*|ratio|.
    if (error*error<=1e-17*std::max(1.0,h/std::abs(ratio)) || std::abs(step)<=4e-16*h) {
      const double side=thin ? -sign : sign;
      return special::location_scale_sum(xi,omega,side*h,side*step);
    }
    h=next;
  }
  return special::kNaN;
}
template<typename Rng>
inline double rsn(Rng& rng,double xi=0,double omega=1,double alpha=0) {
  if (!sn_detail::valid(xi,omega,alpha)) return special::kNaN;
  const double den=std::hypot(1.0,alpha),delta=alpha/den;
  const double u=rng.rnorm(),v=rng.rnorm();
  return xi+omega*(delta*std::abs(u)+v/den);
}
}
}
