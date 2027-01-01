#pragma once
#include "../../core/libm.hpp"
#include "scalar_certificate.hpp"

namespace cppunivariate {
namespace fkml {
namespace joint_certificate {

namespace sc = scalar_certificate;
typedef sc::Box Box;

// Chart centered at (m,s): z' = (1+r)z + t, z=(x-m)/s.
// Numerical curvature only proposes a center and four test points.
struct Proposal {
  long double gr=0, gt=0, rr=0, rt=0, tt=0;

  bool compute(span x, double m, double s, double a, double b) {
    if (!fkml_detail::valid(m,s,a,b)) return false;
    for (double y : x) {
      const auto inv=fkml_detail::inverse(y,m,s,a,b);
      if (!std::isfinite(inv.log_small)) return false;
      const long double p=std::exp(inv.log_small);
      const long double u=inv.left ? p : 1-p, v=inv.left ? 1-p : p;
      if (!(u>0 && v>0)) return false;
      const long double d=std::exp(-inv.log_density)/s;
      const long double g=((1-a)*libm::pow(u,a-2)-(1-b)*libm::pow(v,b-2))/(d*d);
      const long double w=((1-a)*(2-a)*libm::pow(u,a-3)+
                           (1-b)*(2-b)*libm::pow(v,b-3))/(d*d*d)-2*g*g;
      const long double z=(static_cast<long double>(y)-m)/s;
      gr+=1+z*g;
      gt+=g;
      rr+=1+w*z*z;
      rt+=w*z;
      tt+=w;
    }
    const long double det=rr*tt-rt*rt;
    return rr>0 && det>0 && std::isfinite(det);
  }
};

struct Bounds {
  Box gr=0, gt=0, ll=0;
  bool evaluate(span x, double m, double s, double a, double b, double m0, double s0) {
    if (!fkml_detail::valid(m,s,a,b)) return false;
    const Box log_s=sc::logarithm(s);
    for (double y : x) {
      Box g=0, log_d=0;
      if (!sc::observation(y,m,s,a,b,(Box(y)-m)/s,g,log_d)) return false;
      gr=gr+Box(s)/s0+((Box(y)-m0)/s0)*g;
      gt=gt+g;
      ll=ll-log_s-log_d;
    }
    return gr.valid() && gt.valid() && ll.valid();
  }
};

inline long double magnitude(Box x) {
  return std::max(std::abs(x.lo),std::abs(x.hi));
}

// For every maximum d, the score G at probe p satisfies G.d >= G.p.
// For the largest component i of d, use a probe with G_i opposed
// to d_i and |G_i| > |G_j|. This bounds both components by R.
inline FitResult check(span x, FitResult fit, double tol, int limit) {
#if defined(__FAST_MATH__)
  return fit;
#endif
  if (fit.status!=FitStatus::uncertified || fit.a<0 || fit.b<0 ||
      fit.a>=1 || fit.b>=1 || limit-fit.evaluations<11 ||
      !std::numeric_limits<long double>::is_iec559 ||
      std::numeric_limits<long double>::digits<64 ||
      std::fegetround()!=FE_TONEAREST) return fit;
  double m=fit.mu,s=fit.sigma;
  Proposal h;
  for (int i=0;i<5;++i) {
    ++fit.evaluations;
    h={};
    if (!h.compute(x,m,s,fit.a,fit.b)) return fit;
    if (i==4) break;
    const long double det=h.rr*h.tt-h.rt*h.rt;
    const long double r=(h.tt*h.gr-h.rt*h.gt)/det;
    const long double t=(h.rr*h.gt-h.rt*h.gr)/det;
    if (!(std::max(std::abs(r),std::abs(t))<.2L)) return fit;
    m=static_cast<double>(m-s*t/(1+r));
    s=static_cast<double>(s/(1+r));
  }
  const long double radius=std::min(1e-9L,static_cast<long double>(tol)/4)*
                           std::min(1.L,1.L/s);
  const Box error=Box(radius)/(1-Box(radius));
  if (!(radius>0 && radius<1 && error.valid() && error.hi<=tol &&
        (error*s).hi<=tol && (Box(radius)*2).hi<=tol)) return fit;
  for (bool first : {false,true}) for (int sign : {-1,1}) {
    // Probe along a normalized column of the proposed inverse information.
    const long double dr=first ? h.tt : -h.rt, dt=first ? -h.rt : h.rr;
    const long double step=sign*radius/(4*std::max(std::abs(dr),std::abs(dt)));
    const double sp=s/(1+step*dr), mp=m-sp*step*dt;
    Bounds g;
    ++fit.evaluations;
    if (!g.evaluate(x,mp,sp,fit.a,fit.b,m,s)) return fit;
    const Box normal=(first ? g.gr : g.gt)*(-sign);
    const Box margin=normal-magnitude(first ? g.gt : g.gr);
    const Box at=g.gr*(Box(s)/sp-1)+g.gt*((Box(m)-mp)/sp);
    if (!(margin.valid() && margin.lo>0 && at.valid() &&
          (at+margin*radius).lo>0)) return fit;
  }
  Bounds g;
  ++fit.evaluations;
  if (!g.evaluate(x,m,s,fit.a,fit.b,m,s)) return fit;
  const Box gain=(Box(magnitude(g.gr))+magnitude(g.gt))*radius;
  long double ll=0;
  ++fit.evaluations;
  for (double y : x) ll+=distributions::dfkml(y,m,s,fit.a,fit.b,true);
  const double reported=ll;
  const Box delta=Box(g.ll.lo,(g.ll+gain).hi)-reported;
  if (!delta.valid() || magnitude(delta)>9e-11L) return fit;
  return {FitStatus::certified,m,s,fit.a,fit.b,reported,fit.evaluations};
}

}  // namespace joint_certificate
}  // namespace fkml
}  // namespace cppunivariate
