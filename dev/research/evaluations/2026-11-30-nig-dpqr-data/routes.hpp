#pragma once
#include "cppunivariate/distributions/nig/dpqr.hpp"

namespace nig_routes {
namespace n = cppunivariate::distributions::nig_detail;
namespace s = cppunivariate::special;

// IG density in log W/delta² coordinates. On intervals where the normal
// argument is positive, combine its Gaussian exponent with the IG exponent
// before factoring out the saddle value. The remaining factor is Mills' ratio.
inline double mixture_upper(double a,double b,double y) {
  const double g=std::sqrt(a-b)*std::sqrt(a+b);
  const double q=std::hypot(1.,y), z=a*q;
  const double cross=std::fma(g,y,-b);
  const double dot=(g+b*y)/z;
  const double e=dot>0 ? (cross/z)*cross/(1+dot) : z-g-b*y;
  const double saddle=std::log(q/a), mode=-std::log(g);
  const bool crossing=(b>0 && y>0)||(b<0 && y<0);
  const double split=crossing ? std::log(std::abs(y/b)) : 0;
  const auto segment=[&](bool mills,double lo,double hi) {
    const double center=mills ? saddle : mode;
    const double curvature=mills ? z : g;
    const double tilted=center-n::asinh_exp(-std::log(curvature)-n::log_two);
    const double anchor=std::clamp(tilted,lo,hi);
    const double offset=anchor-center;
    const double lc=std::log(curvature)-n::log_two;
    const double base=(mills ? e : 0)+std::exp(lc+2*n::log_sinh_positive(std::abs(offset)*.5)+2*n::log_two);
    const double up=std::exp(lc+offset), down=std::exp(lc-offset);
    const double slope=anchor==tilted ? 0 : up-down+.5;
    const auto half=[&](int direction,double limit) {
      if (limit==0) return s::kNegInf;
      const double width=1/std::max({1.,std::sqrt(up+down),std::abs(slope)});
      const double cap=s::softplus(std::log(limit)-std::log(width));
      const auto delta=[&](double d) {
        const double v=direction*d;
        return up*s::gamma_centered::penalty(v,1.)+
            down*s::gamma_centered::penalty(-v,1.)+slope*v;
      };
      double end=1;
      for (;end<cap;end+=1) {
        const double d=width*std::expm1(end);
        if (d>150 || delta(d)>78) break;
      }
      end=std::min(cap,end);
      const auto integrand=[&](double t) {
        const double d=width*std::expm1(t);
        const double v=anchor+direction*d;
        const double r=std::exp(.5*v);
        const double normal=crossing
            ? -std::copysign(2*std::sqrt(std::abs(b))*std::sqrt(std::abs(y)),b)*
                std::sinh(.5*((anchor-split)+direction*d))
            : std::fma(-b,r,y/r);
        const double term=mills ? -.91893853320467274178+s::normal_log_mills(std::max(0.,normal))
            : s::normal_log_upper(std::min(0.,normal));
        return std::exp(t-delta(d)+term);
      };
      std::array<double,11> cuts{};
      unsigned count=1;
      if (crossing) {
        const double edge=direction*(split-anchor);
        const double normal_width=1/(std::sqrt(std::abs(b))*std::sqrt(std::abs(y)));
        for (double k:{-32.,-8.,-1.,-.125,0.,.125,1.,8.,32.}) {
          const double h=edge+k*normal_width;
          const double t=std::log1p(h/width);
          if (t>0 && t<end) cuts[count++]=t;
        }
      }
      cuts[count++]=end;
      double area=0;
      for (unsigned i=1;i<count;++i) {
        area+=n::integrate(integrand,cuts[i-1],cuts[i],
                           std::max(1,int(std::ceil(cuts[i]-cuts[i-1]))));
        if (std::isnan(area)) return s::kNaN;
      }
      return -.91893853320467274178-anchor*.5-base+std::log(width)+std::log(area);
    };
    return s::log_sum_exp(half(-1,anchor-lo),half(1,hi-anchor));
  };
  if (!crossing)
    return segment(y>=0 && b<=0,s::kNegInf,s::kPosInf);
  return s::log_sum_exp(segment(b>0,s::kNegInf,split),segment(b<0,split,s::kPosInf));
}

inline double mixture(double alpha,double beta,double d,double m,double x,bool lower) {
  const double a=alpha*d, b=(lower ? -beta : beta)*d;
  const double y=(lower ? -1. : 1.)*s::scaled_difference(x,m,d);
  if (!(a>std::abs(b) && std::isfinite(a) && std::isfinite(y))) return s::kNaN;
  const double g=std::sqrt(a-b)*std::sqrt(a+b);
  bool reflect=y<b/g;
  double lp=reflect ? mixture_upper(a,-b,-y) : mixture_upper(a,b,y);
  if (lp>-.25) {
    reflect=!reflect;
    lp=reflect ? mixture_upper(a,-b,-y) : mixture_upper(a,b,y);
  }
  return reflect ? s::log1mexp(lp) : lp;
}

struct Temme {
  double log_prefactor, z, a, b, leading, slope;
  bool complement;
};

inline Temme temme_chart(double alpha,double beta,double d,double m,double x,bool lower) {
  if (lower) beta=-beta, m=-m, x=-x;
  const n::Shape shape(alpha,beta,d);
  const n::Point p=n::point(shape,x,d,m);
  const double z=std::exp(p.log_z);
  const double g=shape.gamma.high/shape.a, rho=shape.b/shape.a;
  const double sinnu=std::exp(-n::log_cosh(p.h));
  const double a=std::exp(shape.log_zeta-p.log_z)*std::pow(std::sinh(p.difference*.5),2);
  const double b=a+g*sinnu;
  const double sign=p.difference>=0 ? 1. : -1.;
  return {-p.penalty+std::log(sinnu)-n::log_two-n::log_pi,
          z,a,b,2*std::sqrt(a)*std::sqrt(b),-2*sign*rho,sign<0};
}

// Temme (3.5)–(3.6) with the denominator factored into the two poles.
// Logarithmic integration panels resolve the Gaussian and both pole widths.
inline double temme_exact(const Temme& t) {
  if (!(t.z>0 && std::isfinite(t.z) && t.a>=0 && t.b>0)) return s::kNaN;
  const double gaussian=1/std::sqrt(2*t.z);
  const double pole=std::sqrt(t.a==0 ? t.b : t.a);
  const double l=std::log(std::min(pole,gaussian))-42;
  const double r=std::log(gaussian)+2.3;
  const auto integrand=[&](double v) {
    const double u=std::exp(v), w=u*u;
    const double first=t.a==0 ? t.slope : (t.leading+t.slope*w)/(w+t.a);
    return std::exp(-2*t.z*w)*u*first/((w+t.b)*std::sqrt(1+w));
  };
  const double area=n::integrate(integrand,l,r,std::max(1,int(std::ceil((r-l)/2))));
  if (t.a==0) return std::log(.5+std::exp(t.log_prefactor)*area);
  const double value=t.log_prefactor+std::log(area);
  return t.complement ? s::log1mexp(value) : value;
}

// Temme (4.1)–(4.3), using Gaussian moments after expanding the combined
// rational weight. Retain the common prefactor to avoid small-tail subtraction.
inline double temme_asymptotic(const Temme& t) {
  const double scale=2*t.z;
  if (!(std::isfinite(scale) && scale*std::min({1.,t.a,t.b})>=256))
    return s::kNaN;
  const double va=1/(scale*t.a), vb=1/(scale*t.b), vc=1/scale;
  double fa=1, fc=1, moment=1;
  std::array<double,19> poles{}, kernel{};
  for (unsigned i=0;i<poles.size();++i) {
    poles[i]=fa-vb*(i==0 ? 0 : poles[i-1]);
    kernel[i]=fc;
    fa*=-va;
    fc*=-(i+.5)*vc/(i+1);
  }
  double sum=0, previous=0;
  for (unsigned i=0;i<poles.size();++i) {
    double coefficient=0;
    for (unsigned j=0;j<=i;++j) coefficient+=poles[j]*kernel[i-j];
    sum+=moment*(t.leading*coefficient+(t.slope/scale)*previous);
    previous=coefficient;
    moment*=i+.5;
  }
  const double value=t.log_prefactor+std::log(sum)-std::log(t.a)-std::log(t.b)
      +.5*(n::log_pi-std::log(scale))-n::log_two;
  return t.complement ? s::log1mexp(value) : value;
}

inline double temme(double a,double b,double d,double m,double x,bool lower) {
  const auto chart=temme_chart(a,b,d,m,x,lower);
  const double asymptotic=temme_asymptotic(chart);
  return std::isnan(asymptotic) ? temme_exact(chart) : asymptotic;
}
}
