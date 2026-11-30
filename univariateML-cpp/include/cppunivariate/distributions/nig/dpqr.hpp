#pragma once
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
  constexpr std::array<double,8> nodes{{.09501250983763744,.2816035507792589,
      .4580167776572274,.6178762444026438,.755404408355003,.8656312023878318,
      .9445750230732326,.9894009349916499}};
  constexpr std::array<double,8> weights{{.1894506104550685,.1826034150449236,
      .1691565193950025,.1495959888165767,.1246289712555339,.0951585116824928,
      .06225352393864789,.02715245941175409}};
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

inline bool valid(double a, double b, double d, double m) {
  return a>std::abs(b) && d>0 && std::isfinite(a) &&
      std::isfinite(d) && std::isfinite(m);
}

inline double log_cosh(double x) {
  const double a=std::abs(x);
  if (a<.5) {
    const double s=std::sinh(a*.5);
    return std::log1p(2*s*s);
  }
  return a-log_two+std::log1p(std::exp(-2*a));
}

inline double log_sinh_positive(double x) {
  if (x<1) return std::log(std::sinh(x));
  return x-log_two+std::log(-std::expm1(-2*x));
}

inline double asinh_exp(double lx) {
  if (lx<350) return std::asinh(std::exp(lx));
  return lx+log_two;
}

struct Shape {
  double a,b,log_a,log_d,log_ad,log_zeta,phi;
  int alpha_exponent;
  special::compensated_log::Number gamma, beta;
  Shape(double alpha,double skew,double delta) {
    namespace c = special::compensated_log;
    int delta_exponent=0;
    a=std::frexp(alpha,&alpha_exponent);
    b=std::scalbn(skew,-alpha_exponent);
    const double d=std::frexp(delta,&delta_exponent);
    // Normalize before forming the sum and product. The low word matters
    // in the normal limit, where a one-word mean can move many SDs.
    beta={b,0};
    const auto product=c::multiply(c::sum(a,-b),c::sum(a,b));
    const double g=std::sqrt(product.high);
    gamma=c::sum(g,(std::fma(-g,g,product.high)+product.low)/(2*g));
    log_a=std::log(alpha);
    log_d=std::log(delta);
    const double exponent=(alpha_exponent+delta_exponent)*log_two;
    log_ad=std::log(a*d)+exponent;
    log_zeta=std::log(gamma.high*d)+exponent;
    phi=std::asinh(b/gamma.high);
  }
};

struct Point {
  double h, log_q, log_z, difference, penalty;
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
  const auto y=std::isfinite(raw.high)
      ? c::Number{std::scalbn(raw.high,-exponent),std::scalbn(raw.low,-exponent)}
      : c::sum(std::scalbn(x,-exponent),-std::scalbn(m,-exponent));
  const double ds=std::scalbn(d,-exponent);
  const double log_y=y.high==0 ? std::log(std::abs(raw.high))
      : std::log(std::abs(y.high))+exponent*log_two;
  const double ratio=y.high/ds;
  const double h=std::isnormal(ratio) ? std::asinh(ratio)
      : std::copysign(asinh_exp(log_y-s.log_d),raw.high);
  const double q=std::hypot(ds,y.high);
  const double log_q=std::log(q)+exponent*log_two;
  const double log_z=std::log(s.a*q)+(s.alpha_exponent+exponent)*log_two;
  double difference=h-s.phi;
  double log_penalty=s.log_zeta+log_two+2*log_sinh_positive(std::abs(difference)/2);
  // Rationalize 1-cos(theta) as sin(theta)^2/(1+cos(theta)) when
  // the directions are not nearly antiparallel. Use a compensated cross
  // product to retain the saddle displacement in concentrated models.
  const double dot=(s.gamma.high*ds+s.b*y.high)/(s.a*q);
  if (dot>-.5) {
    const auto cross=c::add(c::multiply(s.gamma,y),c::negative(c::multiply(s.beta,{ds,0})));
    if (std::isnormal(cross.high)) {
      const double log_sine=std::log(std::abs(cross.high)/(s.a*q));
      log_penalty=log_z+2*log_sine-std::log1p(dot);
      if (std::abs(difference)<1)
        difference=std::copysign(2*asinh_exp((log_penalty-s.log_zeta-log_two)*.5),cross.high);
    } else if (cross.high==0 && s.b!=0 && std::abs(difference)<1e-12) {
      difference=0;
      log_penalty=special::kNegInf;
    }
  }
  return {h,log_q,log_z,difference,std::exp(log_penalty)};
}

inline double log_density(const Shape& s,const Point& p) {
  return s.log_d-2*p.log_q-log_pi+
      special::bessel_k1_log_factor(p.log_z)-p.penalty;
}

inline double log_integral(const Shape& s,double h,double difference,
                           double penalty,int direction,double limit,bool tight) {
  if (limit==0 || std::isinf(penalty)) return special::kNegInf;
  // All segments start at, or travel away from, the exponent's minimum.
  // E(h+d)-E(h) = ζ cosh(h−φ)(cosh(d)−1) + ζ |sinh(h−φ)| sinh(|d|).
  const double log_quad=s.log_zeta+log_cosh(difference);
  const double log_slope=s.log_zeta+log_sinh_positive(std::abs(difference));
  const double log_width=-std::max({0.,.5*log_quad,log_slope});
  const double base_cosh=log_cosh(h);
  const double base_z=s.log_ad+base_cosh;
  const double base_bessel=special::bessel_k1_log_factor(base_z);
  const auto log_sinh_exp=[](double x) {
    return x<-20 ? x : log_sinh_positive(std::exp(x));
  };
  const auto increment=[&](double log_step) {
    return std::exp(log_quad+log_two+2*log_sinh_exp(log_step-log_two))+
        std::exp(log_slope+log_sinh_exp(log_step));
  };
  const auto integrand=[&](double t) {
    const double log_step=log_width+std::log(std::expm1(t));
    const double d=std::exp(log_step);
    const double c=log_cosh(h+direction*d)-base_cosh;
    const double b=special::bessel_k1_log_factor(base_z+c)-base_bessel;
    return std::exp(t-c+b-increment(log_step));
  };
  // For the infinite interval stop after either 64 units of exponent
  // decay or the outer Bessel envelope has decayed by exp(-64).
  double end=1;
  const double cap=special::softplus(std::log(limit)-log_width);
  for (;end<cap && end<16;end+=1) {
    const double log_step=log_width+std::log(std::expm1(end));
    const double d=std::exp(log_step);
    if (increment(log_step)>72 || std::abs(h+direction*d)>std::abs(h)+144) break;
  }
  if (end==16 && cap>16) return special::kNaN;
  end=std::min(end,cap);
  if (end==0) return special::kNegInf;
  const double area=integrate(integrand,0,end,std::max(1,int(std::ceil(end))),
                              tight ? 8e-15 : 2e-13,tight ? 2e-16 : 2e-15);
  return -log_pi-base_cosh+base_bessel-penalty+log_width+std::log(area);
}

inline double density_tail(const Shape& s,const Point& p,bool lower,bool tight) {
  const int direction=lower ? -1 : 1;
  if (direction*p.difference>=0)
    return log_integral(s,p.h,p.difference,p.penalty,direction,special::kPosInf,tight);
  return special::log_sum_exp(
      log_integral(s,s.phi,0,0,direction,special::kPosInf,tight),
      log_integral(s,s.phi,0,0,-direction,std::abs(p.difference),tight));
}

inline double density_selected_tail(const Shape& s,const Point& p,bool lower,bool tight=false) {
  bool direct_lower=p.difference<=0;
  double tail=density_tail(s,p,direct_lower,tight);
  if (tail>-log_two) {
    direct_lower=!direct_lower;
    tail=density_tail(s,p,direct_lower,tight);
  }
  return lower==direct_lower ? tail : special::log1mexp(tail);
}

// Temme's Gaussian saddle expansion, after factoring the two pole
// denominators. If the nearer pole is >= sqrt(256) Gaussian widths away,
// every Taylor denominator is small on the scale of the Gaussian moments.
inline double temme_far_tail(const Shape& s,const Point& p) {
  const double log_scale=log_two+p.log_z;
  const double log_near=std::log(p.penalty);
  const double log_c=log_cosh(p.h);
  const double log_far=special::log_sum_exp(log_near,log_two+s.log_zeta);
  const double inv_near=1/p.penalty, inv_far=std::exp(-log_far);
  const double inv_scale=std::exp(-log_scale);
  const double signed_skew=std::copysign(1.,p.difference)*s.b/s.a;
  const double linear=-signed_skew*std::exp(-.5*(log_near+log_far));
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
  return -p.penalty-log_c-log_two-.5*(log_pi+log_near+log_far-log_scale)
      +std::log1p(correction);
}

inline double selected_tail(const Shape& s,const Point& p,bool lower) {
  if (p.penalty<256) return density_selected_tail(s,p,lower);
  const double tail=std::isinf(p.penalty) ? special::kNegInf : temme_far_tail(s,p);
  return lower==(p.difference<0) ? tail : special::log1mexp(tail);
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
  const double ld=nig_detail::log_density(s,nig_detail::point(s,x,delta,mu));
  return log ? ld : std::exp(ld);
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
  const double lp=nig_detail::selected_tail(s,nig_detail::point(s,q,delta,mu),lower_tail);
  return log_p ? lp : std::exp(lp);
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
    const double ld=nig_detail::log_density(s,nig_detail::point(s,mu,delta,mu));
    const double log_dx=std::log(std::abs(offset))-ld;
    // Symmetry cancels the linear density term. In this tiny median
    // neighborhood both (dx/delta)^2 and alpha*dx^2/delta are < 1e-12.
    if (log_dx-s.log_d+.5*std::max(0.,s.log_ad)<std::log(1e-6)) {
      const double dx=std::copysign(std::exp(log_dx),offset);
      const double x=mu+dx;
      if (mu==0 || std::abs(x)>.02*std::abs(dx)) return x;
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
    const double center=std::fma(delta,s.b/s.gamma.high,mu);
    if (std::isfinite(center)) x=center;
  }
  // The normal core has displacement O(sqrt(-log p)); the eventual
  // exponential tail has displacement O(-log p / (alpha∓beta)).
  if (target<-8) {
    const double rate=alpha-direction*beta;
    double estimate=std::min(width*(std::sqrt(-target)*std::sqrt(2.)),-target/rate);
    const double log_cauchy=s.log_d-nig_detail::log_pi-target;
    if (s.log_a+log_cauchy<-4) estimate=std::exp(log_cauchy);
    const double log_corner=2*s.log_d+s.log_a+nig_detail::log_two-
        nig_detail::log_pi-2*target;
    if (direction*beta>0 && s.log_a+log_corner>4 &&
        log_corner-s.log_d>4 && std::log(rate)+log_corner<-4)
      estimate=std::exp(log_corner);
    if (std::isfinite(estimate) && estimate>width) width=estimate;
  }
  double lo=special::kNegInf, hi=special::kPosInf;
  for (int i=0;i<2200;++i) {
    const auto point=nig_detail::point(s,x,delta,mu);
    const double lp=nig_detail::selected_tail(s,point,left);
    if (std::isnan(lp)) return special::kNaN;
    const bool below=left ? lp<target : lp>target;
    if (below) lo=x; else hi=x;
    if ((below && x==largest) || (!below && x==-largest)) {
      if (std::abs(lp-target)<=margin) return special::kNaN;
      return below ? special::kPosInf : special::kNegInf;
    }
    if (std::isfinite(lo) && std::isfinite(hi)) {
      const double mid=lo*.5+hi*.5;
      const double half_width=hi*.5-lo*.5;
      if (half_width<=2e-12*std::abs(mid) || mid==lo || mid==hi) {
        // Widen the final bracket within the requested x tolerance, then
        // require separated log-tail comparisons at both ends.
        const double half=9e-11*std::abs(mid);
        const auto residual=[&](double at) {
          return nig_detail::selected_tail(s,nig_detail::point(s,at,delta,mu),left)-target;
        };
        const double low=residual(std::max(-largest,mid-half));
        const double high=residual(std::min(largest,mid+half));
        if (left ? low<-margin && high>margin : low>margin && high<-margin)
          return mid;
        // Check bracket candidates on the
        // caller's tail and scale. Refine only the well-scaled central chart,
        // where the smaller absolute log-tail allowance has been checked.
        for (double candidate:{mid,lo,hi}) {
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
        return special::kNaN;
      }
      const double step=direction*(target-lp)*std::exp(lp-nig_detail::log_density(s,point));
      const double next=x-step;
      x=std::isfinite(next) && next>lo+.05*(hi-lo) && next<hi-.05*(hi-lo) ? next : mid;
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
    const double center=std::fma(delta,ratio.high,mu)+delta*ratio.low;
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
