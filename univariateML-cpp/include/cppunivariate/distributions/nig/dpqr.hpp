#pragma once
#include "../../core/libm.hpp"
#include "../../special/bessel_k01.hpp"
#include "../../special/compensated_log.hpp"
#include "../invgauss/dpqr.hpp"
#include <array>

namespace cppunivariate { namespace distributions {
namespace nig_detail {

// Positive smooth kernels in bounded charts. Compare a Gauss panel with
// its two halves. The error estimate is empirical.
template <class F>
inline double panel(const F& f, double l, double r) {
  constexpr std::array<double,8> nodes{{.095012509837637440185,.28160355077925891323,
      .45801677765722738634,.61787624440264374845,.7554044083550030339,
      .86563120238783174388,.94457502307323257608,.9894009349916499326}};
  constexpr std::array<double,8> weights{{.18945061045506849629,.18260341504492358887,
      .16915651939500253819,.14959598881657673208,.12462897125553387205,
      .09515851168249278481,.062253523938647892863,.027152459411754094852}};
  const double mid=(l+r)*.5, half=(r-l)*.5;
  double total=0;
  for (unsigned i=0;i<nodes.size();++i)
    total+=weights[i]*(f(mid-half*nodes[i])+f(mid+half*nodes[i]));
  return half*total;
}

template <class F>
inline double refine(const F& f, double l, double r, double whole,
                     double tol, double relative, int depth, int& budget) {
  if (--budget<0 || !std::isfinite(whole)) return special::kNaN;
  const double mid=(l+r)*.5;
  const double a=panel(f,l,mid), b=panel(f,mid,r), sum=a+b;
  if (std::abs(sum-whole)<=tol+relative*std::abs(sum)) return sum;
  if (depth==0) return special::kNaN;
  const double left=refine(f,l,mid,a,tol*.5,relative,depth-1,budget);
  const double right=refine(f,mid,r,b,tol*.5,relative,depth-1,budget);
  return left+right;
}

template <class F>
inline double integrate(const F& f, double left, double right, int panels,
                        double relative=2e-13, double absolute=2e-15) {
  if (left==right) return 0;
  int budget=4096;
  const double width=(right-left)/panels;
  double total=0;
  for (int i=0;i<panels;++i) {
    const double a=left+i*width, b=i+1==panels ? right : left+(i+1)*width;
    const double whole=panel(f,a,b);
    total+=refine(f,a,b,whole,absolute/panels,relative,20,budget);
  }
  return total;
}

constexpr double log_two=.69314718055994530942;
constexpr double log_pi=1.1447298858494001741;
constexpr double inverse_pi=.31830988618379067154;

inline bool valid(double a, double b, double d, double m) {
  return a>std::abs(b) && d>0 && std::isfinite(a) &&
      std::isfinite(d) && std::isfinite(m);
}

inline double asinh_exp(double lx) {
  if (lx<350) return std::asinh(std::exp(lx));
  return lx+log_two;
}

typedef special::compensated_log::Number Number;

inline Number root(Number v) {
  const double r=std::sqrt(v.high);
  return r>0 ? special::compensated_log::sum(r,(libm::fma(-r,r,v.high)+v.low)/(2*r)) : Number{0,0};
}

inline Number scale(Number v,int exponent) {
  return {std::scalbn(v.high,exponent),std::scalbn(v.low,exponent)};
}

// m*2^e*exp(-penalty). Factors stay on their natural scale, so a logarithm
// is taken once, of the finished value.
struct Scaled {
  double m;
  int e;
  Number penalty;
  double log() const {
    if (!(m>0) || penalty.high==special::kPosInf) return m>=0 ? special::kNegInf : special::kNaN;
    const double v=std::scalbn(m,e);
    const double l=std::isnormal(v) ? std::log(v) : std::log(m)+e*log_two;
    return (l-penalty.high)-penalty.low;
  }
  double value() const {
    if (penalty.high>700) return std::exp(log());
    return std::scalbn(m*(std::exp(-penalty.high)*(1-penalty.low)),e);
  }
};

struct Shape {
  // alpha=a*2^alpha_exponent, delta=d*2^delta_exponent; beta and gamma
  // share alpha's exponent.
  double a,b,d,log_d,log_ad,log_zeta,phi;
  int alpha_exponent,delta_exponent;
  Number gamma, beta;
  Shape(double alpha,double skew,double delta) {
    namespace c = special::compensated_log;
    a=std::frexp(alpha,&alpha_exponent);
    b=std::scalbn(skew,-alpha_exponent);
    d=std::frexp(delta,&delta_exponent);
    // Normalize before forming the sum and product. The low word matters
    // in the normal limit, where a one-word mean can move many SDs.
    beta={b,0};
    gamma=root(c::multiply(c::sum(a,-b),c::sum(a,b)));
    log_d=std::log(delta);
    const double exponent=(alpha_exponent+delta_exponent)*log_two;
    log_ad=std::log(a*d)+exponent;
    log_zeta=std::log(gamma.high*d)+exponent;
    phi=std::asinh(b/gamma.high);
  }
};

// z*K1(z)*exp(z), and the same at z=m*2^e beyond the binary64 range.
constexpr double sqrt_half_pi=1.2533141373155002512;
inline double bessel_factor(double z) {
  if (z<1e-300) return 1;
  if (z<1e-5) return std::exp(z)*special::bessel_k1_small_factor(z);
  if (z<32) return z*special::bessel_k01_scaled(1,z);
  return sqrt_half_pi*std::sqrt(z)*(1+special::bessel_k01_asymptotic(1,1/z));
}
inline Scaled bessel_factor(double m,int e) {
  const double z=std::scalbn(m,e);
  if (z<32) return {bessel_factor(z),0,{0,0}};
  const int odd=e&1;
  return {sqrt_half_pi*std::sqrt(odd ? 2*m : m)*
      (1+special::bessel_k01_asymptotic(1,1/z)),(e-odd)/2,{0,0}};
}

// Geometry at one abscissa, with h=asinh((x-mu)/delta) and E the exponent
// zeta*(cosh(h-phi)-1). Lengths carry 2^exponent, and products of a rate
// and a length 2^unit.
struct Point {
  double h, difference;     // h, h-phi
  double q, z;              // cosh(h)*delta and alpha*q, scaled
  double rise, fall;        // (1+tanh(h))/2 and (1-tanh(h))/2
  double curvature, slope;  // zeta*cosh(h-phi), zeta*|sinh(h-phi)|, scaled
  int exponent, unit;
  Number penalty;           // E itself
};

inline Point point(const Shape& s,double x,double d,double m) {
  namespace c = special::compensated_log;
  const auto raw=c::sum(x,-m);
  const double size=std::isfinite(raw.high) ? std::max(std::abs(raw.high),d)
      : std::max({std::abs(x),std::abs(m),d});
  int exponent=0;
  std::frexp(size,&exponent);
  // Preserve close x and mu before scaling. If their difference overflowed,
  // rescale the operands before subtracting.
  const Number y=std::isfinite(raw.high) ? scale(raw,-exponent)
      : c::sum(std::scalbn(x,-exponent),-std::scalbn(m,-exponent));
  const double ds=std::scalbn(d,-exponent);
  Point p{};
  p.exponent=exponent;
  p.unit=s.alpha_exponent+exponent;
  const double ratio=y.high/ds;
  p.h=raw.high==0 ? 0 : std::isnormal(ratio) ? std::asinh(ratio)
      : std::copysign(asinh_exp((y.high==0 ? std::log(std::abs(raw.high))
          : std::log(std::abs(y.high))+exponent*log_two)-s.log_d),raw.high);
  const Number q=root(c::add(c::multiply({ds,0},{ds,0}),c::multiply(y,y)));
  const Number z=c::multiply({s.a,0},q);
  p.q=q.high;
  p.z=z.high;
  // Rationalize whichever of q+y and q-y cancels.
  const double large=(1+std::abs(y.high)/q.high)*.5;
  const double small=ds/q.high*(ds/q.high)/(4*large);
  p.rise=y.high<0 ? small : large;
  p.fall=y.high<0 ? large : small;
  // With theta the angle between (gamma,beta) and (delta,y), E=z*(1-cos(theta))
  // and z^2-dot^2=cross^2. The compensated cross product retains the saddle
  // displacement in concentrated models.
  const Number zeta=c::multiply(s.gamma,{ds,0}), skewed=c::multiply(s.beta,y);
  const Number dot=c::add(zeta,skewed);
  const Number cross=c::add(c::multiply(s.gamma,y),c::negative(c::multiply(s.beta,{ds,0})));
  if (dot.high>0) {
    const int half=p.unit/2;
    const Number scaled=scale(cross,half);
    p.penalty=scale(c::divide(c::multiply(scaled,scaled),c::add(z,dot)),p.unit-2*half);
  } else p.penalty=scale(c::add(z,c::negative(dot)),p.unit);
  if (!std::isfinite(p.penalty.high)) p.penalty={special::kPosInf,0};
  p.difference=p.h-s.phi;
  if (cross.high==0 && s.b!=0) p.difference=0;
  else if (dot.high>0 && std::isnormal(cross.high) && std::isnormal(zeta.high)) {
    const double sine=std::abs(cross.high)/std::sqrt(2*zeta.high*(z.high+dot.high));
    if (sine<1) p.difference=std::copysign(2*std::asinh(sine),cross.high);
  }
  // cosh(h-phi) and sinh(h-phi) times zeta are a*q-b*y and a*y-b*q.
  const double by=skewed.high, ay=s.a*y.high, bq=s.b*q.high;
  p.curvature=by<=0 ? z.high-by
      : (s.a*ds*(s.a*ds)+s.gamma.high*y.high*(s.gamma.high*y.high))/(z.high+by);
  p.slope=std::abs(by<=0 ? ay-bq
      : cross.high*((s.gamma.high*y.high+s.b*ds)/(ay+bq)));
  return p;
}

// The exponent's minimum h=phi, in units of delta. Its curvature is zeta.
inline Point saddle(const Shape& s) {
  Point p{};
  p.h=s.phi;
  p.exponent=s.delta_exponent;
  p.unit=s.alpha_exponent+s.delta_exponent;
  p.q=s.d*s.a/s.gamma.high;
  p.z=s.a*p.q;
  p.rise=(s.a+s.b)/(2*s.a);
  p.fall=(s.a-s.b)/(2*s.a);
  p.curvature=s.gamma.high*s.d;
  return p;
}

inline Scaled density(const Shape& s,const Point& p) {
  Scaled f=bessel_factor(p.z,p.unit);
  f.m*=s.d/p.q/p.q*inverse_pi;
  f.e+=s.delta_exponent-2*p.exponent;
  f.penalty=p.penalty;
  return f;
}

inline double log_density(const Shape& s,const Point& p) {
  return density(s,p).log();
}

// Integral of the density from p, over |h| displacements up to limit. Every
// segment starts at, or travels away from, the exponent's minimum, so
// E(h+d)-E(h)=curvature*(cosh(d)-1)+slope*sinh(d)
// has no cancellation; nor does
// cosh(h+d)/cosh(h)=forward*exp(d)+backward*exp(-d).
inline Scaled tail_integral(const Point& p,int direction,double limit,bool tight) {
  if (limit==0 || p.penalty.high==special::kPosInf) return {0,0,{0,0}};
  const double forward=direction>0 ? p.rise : p.fall;
  const double backward=direction>0 ? p.fall : p.rise;
  const int odd=p.unit&1;
  // The square root stays representable when the curvature does not.
  const double bend=std::scalbn(std::sqrt(odd ? 2*p.curvature : p.curvature),(p.unit-odd)/2);
  const double slope=std::scalbn(p.slope,p.unit);
  const double width=1/std::max({1.,bend,slope});
  const double z=std::scalbn(p.z,p.unit);
  // From z=32 the factor sqrt(z) moves into the prefactor.
  const bool large=z>=32;
  const double unit_factor=large ? sqrt_half_pi*std::sqrt(z) : 1;
  const auto increment=[&](double v) {
    const double u=bend*v;
    return u*u/(2*(1+v))+slope*(v+v/(1+v))*.5;
  };
  const auto growth=[&](double v) {return forward*(1+v)+backward/(1+v);};
  const auto integrand=[&](double t) {
    const double m=std::expm1(t), v=std::expm1(width*m);
    const double decay=increment(v);
    if (!(decay<745)) return 0.;
    const double g=growth(v), at=z*g;
    const double bessel=large && at>=32
        ? std::sqrt(g)*(1+special::bessel_k01_asymptotic(1,1/at))
        : bessel_factor(at)/unit_factor;
    return (1+m)*bessel*std::exp(-decay)/g;
  };
  // For the infinite interval stop after 72 units of exponent decay or
  // once 1/cosh(h) has decayed by 1e-30.
  double end=1;
  const double cap=std::log1p(limit/width);
  for (;end<cap && end<16;end+=1) {
    const double v=std::expm1(width*std::expm1(end));
    if (increment(v)>72 || growth(v)>1e30) break;
  }
  if (end==16 && cap>16) return {special::kNaN,0,{0,0}};
  end=std::min(end,cap);
  if (end==0) return {0,0,{0,0}};
  const double area=integrate(integrand,0,end,std::max(1,int(std::ceil(end))),
                              tight ? 8e-15 : 2e-13,tight ? 2e-16 : 2e-15);
  Scaled total{area*width*inverse_pi,0,p.penalty};
  if (large) {
    total.m*=sqrt_half_pi*std::sqrt(odd ? 2*p.z : p.z);
    total.e=(p.unit-odd)/2;
  }
  return total;
}

inline Scaled density_tail(const Shape& s,const Point& p,bool lower,bool tight) {
  const int direction=lower ? -1 : 1;
  const bool away=direction*p.difference>=0;
  const Point from=away ? p : saddle(s);
  Scaled total=tail_integral(from,direction,special::kPosInf,tight);
  if (!away) total.m+=tail_integral(from,-direction,std::abs(p.difference),tight).m;
  // Divide by cosh at the starting point.
  total.m*=s.d/from.q;
  total.e+=s.delta_exponent-from.exponent;
  return total;
}

// One tail on both scales, the smaller one whenever they are separated.
struct Tail {
  double log, value;
  bool lower;
  double probability(bool lower_tail,bool log_p) const {
    if (lower==lower_tail) return log_p ? log : value;
    if (!log_p) return 1-value;
    return value>.5 ? special::log1mexp(log) : std::log1p(-value);
  }
};

inline Tail density_small_tail(const Shape& s,const Point& p,bool tight) {
  bool lower=p.difference<=0;
  Scaled tail=density_tail(s,p,lower,tight);
  if (tail.value()>.5) {
    lower=!lower;
    tail=density_tail(s,p,lower,tight);
  }
  return {tail.log(),tail.value(),lower};
}

inline double density_selected_tail(const Shape& s,const Point& p,bool lower,bool tight=false) {
  return density_small_tail(s,p,tight).probability(lower,true);
}

// Temme's Gaussian saddle expansion, after factoring the two pole
// denominators. If the nearer pole is >= sqrt(256) Gaussian widths away,
// every Taylor denominator is small on the scale of the Gaussian moments.
inline Scaled temme_tail(const Shape& s,const Point& p) {
  const double near=std::scalbn(p.penalty.high,-p.unit);
  const double far=near+2*s.gamma.high*std::scalbn(s.d,s.delta_exponent-p.exponent);
  const double inv_near=1/p.penalty.high, inv_far=1/std::scalbn(far,p.unit);
  const double inv_scale=1/std::scalbn(2*p.z,p.unit);
  const double signed_skew=std::copysign(1.,p.difference)*s.b/s.a;
  const double linear=-signed_skew*std::sqrt(inv_near)*std::sqrt(inv_far);
  std::array<double,17> poles{}, jacobian{};
  double power=1, coefficient=1;
  for (unsigned i=0;i<poles.size();++i) {
    poles[i]=power-inv_far*(i==0 ? 0 : poles[i-1]);
    jacobian[i]=coefficient;
    power*=-inv_near;
    coefficient*=-(i+.5)*inv_scale/(i+1);
  }
  double correction=0, previous=1, moment=.5;
  for (unsigned i=1;i<poles.size();++i) {
    double current=0;
    for (unsigned j=0;j<=i;++j) current+=poles[j]*jacobian[i-j];
    correction+=moment*(current+linear*previous);
    previous=current;
    moment*=i+.5;
  }
  // exp(-E)/(2*cosh(h))*sqrt(2*z/(pi*near*far))*(1+correction)
  return {s.d/p.q*std::sqrt(p.z/(2*far))*std::sqrt(inv_near*inverse_pi)*(1+correction),
      s.delta_exponent-p.exponent,p.penalty};
}

inline double temme_far_tail(const Shape& s,const Point& p) {
  return temme_tail(s,p).log();
}

inline Tail small_tail(const Shape& s,const Point& p) {
  if (p.penalty.high<256) return density_small_tail(s,p,false);
  const bool lower=p.difference<0;
  if (std::isinf(p.penalty.high)) return {special::kNegInf,0,lower};
  const Scaled tail=temme_tail(s,p);
  return {tail.log(),tail.value(),lower};
}

inline double selected_tail(const Shape& s,const Point& p,bool lower) {
  return small_tail(s,p).probability(lower,true);
}

// Solve P(0<X-mu<u)=mass for beta=0 without forming 1/2+mass. The symmetric
// density decreases, so the mass is concave in u and Newton rises
// monotonically from zero. NaN when the residual does not close.
inline double central_displacement(const Shape& s,double delta,double mass) {
  double u=0;
  for (int i=0;i<60;++i) {
    const Point at=point(s,u,delta,0);
    // cosh(phi)=1 here, so the integral needs no further factor.
    const double residual=mass-tail_integral(saddle(s),1,at.difference,false).value();
    const double step=residual/density(s,at).value();
    if (!std::isfinite(step)) return special::kNaN;
    u+=step;
    // The next error is quadratic in this residual.
    if (std::abs(residual)<=1e-9*mass) return u;
  }
  return special::kNaN;
}

// Enclose the probability on the caller's tail before applying its scale.
inline bool backward_accurate(double lp,double margin,bool same_tail,double p,bool log_p) {
  if (!std::isfinite(lp) || lp+margin>=0) return false;
  double low=lp-margin, high=lp+margin;
  if (!same_tail) {
    const double complement_low=special::log1mexp(high);
    high=special::log1mexp(low);
    low=complement_low;
  }
  constexpr double tol=1e-12;
  if (log_p)
    return std::max(std::abs(low-p),std::abs(high-p))<=tol*std::abs(p);
  const double supplied_log=std::log(p);
  return low-supplied_log>=std::log1p(-tol) && high-supplied_log<=std::log1p(tol);
}

} // namespace nig_detail

inline double dnig(double x,double alpha,double beta,double delta,double mu,bool log) {
  if (!nig_detail::valid(alpha,beta,delta,mu) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  const nig_detail::Shape s(alpha,beta,delta);
  const auto f=nig_detail::density(s,nig_detail::point(s,x,delta,mu));
  return log ? f.log() : f.value();
}

inline double pnig(double q,double alpha,double beta,double delta,double mu,
                   bool lower_tail,bool log_p) {
  if (!nig_detail::valid(alpha,beta,delta,mu) || std::isnan(q)) return special::kNaN;
  if (std::isinf(q)) {
    const bool zero=(q<0)==lower_tail;
    return log_p ? (zero ? special::kNegInf : 0.) : (zero ? 0. : 1.);
  }
  if (q==mu && beta==0) return log_p ? -nig_detail::log_two : .5;
  const nig_detail::Shape s(alpha,beta,delta);
  return nig_detail::small_tail(s,nig_detail::point(s,q,delta,mu)).probability(lower_tail,log_p);
}

inline double qnig(double p,double alpha,double beta,double delta,double mu,
                   bool lower_tail,bool log_p) {
  if (!nig_detail::valid(alpha,beta,delta,mu)) return special::kNaN;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  if (tails.lower==special::kNegInf) return special::kNegInf;
  if (tails.upper==special::kNegInf) return special::kPosInf;
  const nig_detail::Shape s(alpha,beta,delta);
  if (beta==0) {
    const double offset=special::probability_offset(p,log_p)*(lower_tail ? 1. : -1.);
    if (offset==0) return mu;
    if (std::abs(offset)<.25) {
      const double u=nig_detail::central_displacement(s,delta,std::abs(offset));
      if (!std::isnan(u)) return offset<0 ? mu-u : mu+u;
    }
  }
  const bool left=tails.lower<=tails.upper;
  const double target=left ? tails.lower : tails.upper;
  const double margin=8e-13+5e-13*std::max(0.,std::abs(target)-32);
  const double direction=left ? -1. : 1.;
  const double largest=std::numeric_limits<double>::max();
  const double log_width=s.log_d+std::log(s.a/s.gamma.high)-.5*s.log_zeta;
  double width=std::exp(s.log_zeta>0 ? log_width : s.log_d);
  width=std::max(std::numeric_limits<double>::denorm_min(),std::min(largest,width));
  double x=mu;
  if (s.log_zeta>0) {
    const double center=libm::fma(delta,s.b/s.gamma.high,mu);
    if (std::isfinite(center)) x=center;
  }
  // The normal core has displacement O(sqrt(-log p)); the eventual
  // exponential tail has displacement O(-log p / (alpha∓beta)).
  if (target<-8) {
    const double rate=alpha-direction*beta, log_alpha=std::log(alpha);
    double estimate=std::min(width*(std::sqrt(-target)*std::sqrt(2.)),-target/rate);
    const double log_cauchy=s.log_d-nig_detail::log_pi-target;
    if (log_alpha+log_cauchy<-4) estimate=std::exp(log_cauchy);
    const double log_corner=2*s.log_d+log_alpha+nig_detail::log_two-
        nig_detail::log_pi-2*target;
    if (direction*beta>0 && log_alpha+log_corner>4 &&
        log_corner-s.log_d>4 && std::log(rate)+log_corner<-4)
      estimate=std::exp(log_corner);
    if (std::isfinite(estimate) && estimate>width) width=estimate;
  }
  // Signed Newton displacement. The residual is formed on the natural scale
  // of the smaller tail when that is a normal number, so neither log(p) nor
  // the logarithm of a tail near its target is rounded first.
  const double natural=special::smaller_probability(p,left,lower_tail,log_p);
  const bool same_log=log_p && left==lower_tail;
  const auto residual_at=[&](const nig_detail::Tail& tail) {
    if (!same_log && natural>std::numeric_limits<double>::min())
      return std::log1p((tail.probability(left,false)-natural)/natural);
    return tail.probability(left,true)-target;
  };
  const auto newton_step=[&](const nig_detail::Point& at,const nig_detail::Tail& tail,double residual) {
    const auto f=nig_detail::density(s,at);
    const double lp=tail.probability(left,true);
    return -direction*residual*std::exp(lp-f.log());
  };
  const auto accepted=[&](double mid) {
    // Require separated log-tail comparisons within the requested x tolerance.
    const double half=9e-11*std::abs(mid);
    const auto residual=[&](double at) {
      return nig_detail::selected_tail(s,nig_detail::point(s,at,delta,mu),left)-target;
    };
    const double low=residual(std::max(-largest,mid-half));
    const double high=residual(std::min(largest,mid+half));
    return left ? low<-margin && high>margin : low>margin && high<-margin;
  };
  double lo=special::kNegInf, hi=special::kPosInf, last=special::kPosInf;
  int polished=0;
  for (int i=0;i<2200;++i) {
    const auto point=nig_detail::point(s,x,delta,mu);
    const auto tail=nig_detail::small_tail(s,point);
    const double lp=tail.probability(left,true);
    if (std::isnan(lp)) return special::kNaN;
    const double residual=residual_at(tail);
    const bool below=left ? residual<0 : residual>0;
    if (below) lo=x; else hi=x;
    if ((below && x==largest) || (!below && x==-largest)) {
      if (std::abs(lp-target)<=margin) return special::kNaN;
      return below ? special::kPosInf : special::kNegInf;
    }
    // Newton is quadratic in the log tail: from here one step reaches rounding.
    // If three such steps cannot be verified, more of them will not be either:
    // verification is the expensive part, so leave it to the narrow bracket.
    const bool converged=std::abs(residual)<=1e-9 && polished++<3;
    if (converged || (std::isfinite(lo) && std::isfinite(hi))) {
      double mid=lo*.5+hi*.5;
      const double half_width=hi*.5-lo*.5;
      const double next=x-newton_step(point,tail,residual);
      const bool narrow=half_width<=1e-15*std::abs(mid) || mid==lo || mid==hi;
      if (converged || narrow) {
        if (converged && std::isfinite(next)) mid=next;
        if (accepted(mid)) return mid;
        // Check bracket candidates on the
        // caller's tail and scale. Refine only the well-scaled central chart,
        // where the smaller absolute log-tail allowance has been checked.
        for (double candidate:{mid,lo,hi}) {
          if (!std::isfinite(candidate)) continue;
          const auto at=nig_detail::point(s,candidate,delta,mu);
          const double ordinary=nig_detail::selected_tail(s,at,left);
          if (nig_detail::backward_accurate(ordinary,margin,left==lower_tail,p,log_p))
            return candidate;
          if (target>=-8 && std::abs(s.log_ad)<=16 && std::abs(at.h)<=16) {
            const double refined=nig_detail::density_selected_tail(s,at,left,true);
            constexpr double central_margin=8e-14;
            if (nig_detail::backward_accurate(refined,central_margin,left==lower_tail,p,log_p)
                && nig_detail::backward_accurate(ordinary,
                    central_margin+std::abs(refined-ordinary),left==lower_tail,p,log_p))
              return candidate;
          }
        }
        if (narrow) return special::kNaN;
      }
      // Bisect whenever Newton leaves the bracket or fails to halve its step.
      const bool shrinking=next>lo && next<hi && std::abs(next-x)<=.5*last;
      last=shrinking ? std::abs(next-x) : half_width;
      x=shrinking ? next : mid;
    } else {
      const double next=x+(below ? width : -width);
      x=std::isfinite(next) ? next : (below ? largest : -largest);
      if (x==lo || x==hi) x=std::nextafter(x,below ? special::kPosInf : special::kNegInf);
      width=std::min(largest,width*2);
    }
  }
  return special::kNaN;
}

template <typename Rng>
inline double rnig(Rng& rng,double alpha,double beta,double delta,double mu) {
  if (!nig_detail::valid(alpha,beta,delta,mu)) return special::kNaN;
  const nig_detail::Shape s(alpha,beta,delta);
  // Sample W in units of delta/gamma or, close to Lévy, in delta²
  // units. Both use the existing IG sampler's normal-square and
  // Bernoulli root selection.
  const bool levy=s.log_zeta<0;
  const double zeta=std::exp(s.log_zeta);
  const double log_unit=levy ? 2*s.log_d : 2*s.log_d-s.log_zeta;
  if (s.log_zeta>std::log(1e6)) {
    // In concentrated IG draws, keep W/mean-1 separate from 1. The
    // exact reciprocal roots are exp(±2*asinh(|Z|/(2*sqrt(zeta)))).
    const double z=rng.rnorm();
    const double root=2*std::asinh(std::abs(z)*.5*std::exp(-.5*s.log_zeta));
    const double v=rng.runif(0.,1.)<=1/(1+std::exp(-root)) ? -root : root;
    const double normal=rng.rnorm();
    const auto ratio=special::compensated_log::divide(s.beta,s.gamma);
    const double center=libm::fma(delta,ratio.high,mu)+delta*ratio.low;
    const double shift=std::expm1(v);
    const double drift=shift==0 || beta==0 ? 0 : std::copysign(
        std::exp(s.log_d+std::log(std::abs(ratio.high))+std::log(std::abs(shift))),
        std::signbit(beta)==std::signbit(shift) ? 1. : -1.);
    const double noise=normal==0 ? 0 : std::copysign(
        std::exp(.5*(log_unit+v)+std::log(std::abs(normal))),normal);
    return center+(drift+noise);
  }
  double log_w;
  if (zeta>=.25) {
    const double mean=levy ? 1/zeta : 1.;
    const double w=rinvgauss(rng,mean,levy ? 1. : zeta);
    // With a finite RNG draw, the existing quadratic can form 0*Inf
    // when its normal square is zero. Its two roots then both equal mean.
    log_w=std::log(std::isnan(w) ? mean : w);
  } else {
    const double z=rng.rnorm(), v=z*z;
    const double root=v*.5+zeta+std::abs(z)*std::sqrt(v*.25+zeta);
    const double log_root=root>0 ? std::log(root)
        : special::log_sum_exp(2*std::log(std::abs(z)),s.log_zeta);
    const double u=rng.runif(0.,1.);
    log_w=u<=1/(1+std::exp(s.log_zeta-log_root))
        ? -log_root : log_root-2*s.log_zeta;
  }
  const double z=rng.rnorm();
  const double lw=log_unit+log_w;
  const double noise=z==0 ? 0 : std::copysign(std::exp(.5*lw+std::log(std::abs(z))),z);
  const double drift=beta==0 ? 0 : std::copysign(std::exp(lw+std::log(std::abs(beta))),beta);
  return (mu+drift)+noise;
}

} }
