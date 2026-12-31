// Conditional likelihood limits with a held location and free scale.
// See 2026-12-29-sas-geometry.md for the sufficient comparisons.
#pragma once
#include "dpqr.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/span.hpp"

namespace cppunivariate { namespace sas_detail {

inline Real kernel_slope(Real u) {
  const Real z=std::sinh(u);
  return z*z*std::tanh(u);
}

// The arguments of the increasing quantile U = asinh(Z) at two data
// levels of an affine fit are -a and b, both distances positive.
struct Boundary {
  int iterations=0;
  bool exhausted=false;
  StopDetail detail;

  template<class LeftOfRoot>
  Real bisect(Real low,Real high,int cap,LeftOfRoot left) {
    while (high-low>Real(1e-14)*high) {
      if (iterations>=cap) {exhausted=true; return NAN;}
      ++iterations;
      const Real mid=low+(high-low)/2;
      if (mid==low || mid==high) break;
      if (left(mid)) low=mid;
      else high=mid;
    }
    return low+(high-low)/2;
  }

  // Solve p H(a) = q H(b) = 1/(a+b), H = -g'. Eliminate the
  // distance on the less frequent side to avoid cancellation.
  bool pair(Real p,Real q,int cap,Real& a,Real& b) {
    if (p<q) return pair(q,p,cap,b,a);
    a=bisect(0,2,cap,[&](Real t) {
      const Real w=p*kernel_slope(t);
      const Real other=1/w-t;
      return other>0 && q*kernel_slope(other)>w;
    });
    if (!(a>0)) return false;
    b=p==q ? a : 1/(p*kernel_slope(a))-a;
    return b>0 && std::isfinite(b);
  }

  // The two levels lie on one side of mu. On the log-distance scale
  // the limit is an ordinary location-scale family with kernel g.
  void one_side(span x,double mu,double delta,double near,double far,
                std::size_t hits,int cap) {
    const Real r=std::abs(Real(near)-mu);
    const Real log_r=std::log(r);
    const auto log_ratio=[&](double v) {
      return std::log1p(std::abs(Real(v)-near)/r);
    };
    Real width,offset,ll=0;
    if (std::isnan(delta)) {
      const Real p=Real(hits)/x.size(), q=Real(x.size()-hits)/x.size();
      Real a,b;
      if (!pair(p,q,cap,a,b)) return;
      width=log_ratio(far)/(a+b);
      offset=width*a;
    } else {
      width=1/Real(delta);
      offset=bisect(0,log_ratio(far),cap,[&](Real t) {
        Real slope=0;
        for (double v:x) slope+=kernel_slope((log_ratio(v)-t)/width);
        return slope>0;
      });
    }
    if (!(width>0 && std::isfinite(width) && std::isfinite(offset))) return;
    for (double v:x) {
      const Real u=log_ratio(v);
      ll+=log_kernel(std::sinh((u-offset)/width))-half_log_tau-std::log(width)-log_r-u;
    }
    detail=limit_detail({mu,double(log_r+offset),double(width)},ll,
        near>mu ? StopModel::TranslatedExpAsinh : StopModel::ReflectedExpAsinh);
  }

  // If a comparison applies, never fall back to an interior candidate
  // on budget exhaustion or an unrepresentable limit.
  bool check(span x,double mu,double epsilon,double delta,int maxit) {
    const int cap=static_cast<int>(solver_budget(maxit));
    double low=x[0],high=x[0];
    for (double v:x) {low=std::min(low,v); high=std::max(high,v);}
    const bool two=std::all_of(x.begin(),x.end(),[&](double v){return v==low || v==high;});
    if (mu<low || mu>high) {
      const double near=mu<low ? low : high, far=mu<low ? high : low;
      if (std::isnan(epsilon)) {
        const std::size_t hits=std::count(x.begin(),x.end(),near);
        if (std::isnan(delta)) {
          if (!two || hits<x.size()-hits) return false;
        } else if (near!=far) {
          // A strict margin below delta H(delta log R) = 1 suffices.
          const Real span_log=std::log1p(std::abs(Real(far)-near)/std::abs(Real(near)-mu));
          const Real w=Real(delta)*span_log;
          if (!(std::isnormal(span_log) && w<=.5 && delta*w*w*w<=.25)) return false;
        }
        one_side(x,mu,delta,near,far,hits,cap);
        return true;
      }
      if (low!=high) return false;
    }
    if (!std::isnan(delta) || !two) return false;

    const std::size_t left=std::count_if(x.begin(),x.end(),[&](double v){return v<mu;});
    const Real p=Real(left)/x.size(),q=Real(x.size()-left)/x.size();
    const Real dl=std::abs(Real(mu)-low),dr=std::abs(Real(high)-mu);
    Real a,b,scale,center;
    if (std::isnan(epsilon)) {
      // The radius ratio bound implies |(low+high-2mu)/(high-low)| < 1/4.
      if (!(std::max(dl,dr)/std::min(dl,dr)<=1.5)) return false;
      if (!pair(p,q,cap,a,b)) return true;
      scale=dl/(a+b)+dr/(a+b);
      center=Real(low)+scale*a;
    } else {
      // Equality must hold before rounding either residual.
      if (low!=high) {
        const auto u=tw::sum(mu,-low),v=tw::sum(high,-mu);
        if (u.high!=v.high || u.low!=v.low) return false;
      }
      const Real e=epsilon;
      const Real t=bisect(0,std::abs(e)+2,cap,[&](Real z) {
        const Real score=(left ? p*kernel_slope(z+e) : 0)+
                         (left<x.size() ? q*kernel_slope(z-e) : 0);
        return score<1/z;
      });
      if (!(t>0)) return true;
      a=t+e; b=t-e;
      scale=dl/t;
      center=mu+scale*e;
    }
    Real avg=-std::log(scale)-half_log_tau;
    if (left) avg+=p*log_kernel(std::sinh(a));
    if (left<x.size()) avg+=q*log_kernel(std::sinh(b));
    detail=limit_detail({double(center),double(scale)},x.size()*avg,StopModel::AsinhNormal);
    return true;
  }
};

} } // namespace cppunivariate::sas_detail
