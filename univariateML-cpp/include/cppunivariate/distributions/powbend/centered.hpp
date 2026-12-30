// A second natural chart for narrow samples far from the origin.
#pragma once
#include "lattice.hpp"
#include "../../core/span.hpp"

namespace cppunivariate {
namespace powbend_detail {
namespace centered {

typedef power_lattice::Real Real;

// D(k)=b^2 [(k-b)/b - log(k/b)] is about half the squared deviation.
// The series removes the subtraction of nearly equal first-order terms.
inline Real deviance(Real u, Real b) {
  const Real t=u/b;
  if (std::abs(t)>=.125) return b*b*(t-std::log1p(t));
  Real y=Real(1)/24;
  for (int j=23; j>=2; --j) y=(j%2 ? Real(-1) : Real(1))/j+t*y;
  return y*u*u;
}

struct Solution {
  Real s=NAN, w=NAN;
  int steps=0;
};

// At fixed b=sample mean, write the log weight as -a*u-g*D, u=k-b.
// Unlike log k and k, the two statistics stay well separated even for
// ranks near INT_MAX. Strict convexity still holds in this affine chart.
inline Solution solve(ispan x, Real b, Real tol, int maxit) {
  Real target=0, offset=0;
  for (int k:x) {
    target+=deviance(k-b,b);
    offset+=k-b;
  }
  target/=x.size();
  offset/=x.size();
  Real a=1/b, g=1/(2*target), previous=INFINITY;
  const Real eps=std::numeric_limits<Real>::epsilon();
  for (int it=1; it<=maxit; ++it) {
    if (!(g>0 && a+g*b>0)) return {};
    const Real mode=std::floor(b-a/(g+a/b));
    if (!(mode>=1) || std::abs(mode-b)>512) return {};
    const Real m=mode-b;
    const Real centre=a*m+g*deviance(m,b);
    Real z=0, eu=0, ed=0, euu=0, eud=0, edd=0;
    for (int dir : {-1,1}) {
      for (int j=dir<0 ? 0 : 1;; ++j) {
        if (j>8192) return {};
        if (mode+j*dir<1) break;
        const Real u=m+j*dir, d=deviance(u,b), logw=centre-a*u-g*d;
        // The slope is monotone. Once steep, the outward remainder
        // is geometrically bounded even after weighting by D^2.
        if (logw < -175 && dir*(a+g*b*u/(b+u))>.01) break;
        const Real w=std::exp(logw);
        z+=w; eu+=w*u; ed+=w*d; euu+=w*u*u; eud+=w*u*d; edd+=w*d*d;
      }
    }
    eu/=z; ed/=z;
    const Real A=euu/z-eu*eu, C=eud/z-eu*ed, H=edd/z-ed*ed;
    const Real det=A*H-C*C;
    if (!(A>0 && det>1024*eps*A*H)) return {};
    eu-=offset;  // Account for rounding the sample mean to b.
    const Real da=(H*eu-C*(ed-target))/det;
    const Real dg=(A*(ed-target)-C*eu)/det;
    const Real s=-g*b*b, w=a+g*b;
    const Real step=std::max(std::abs(dg/g),std::abs((da+b*dg)/w));
    // Both natural-coordinate updates and the public Newton error
    // must be small. Require a second settled step for confirmation.
    const Real err=std::max(step,std::abs(da)/std::sqrt(g));
    if (it>1 && err<tol/16 && previous<std::sqrt(tol)/4 &&
        err<=std::max(128*eps,8*previous*previous)) return {s,w,it};
    if (!std::isfinite(err)) return {};
    const Real scale=std::min(Real(1),Real(.5)/std::max(Real(.5),err));
    a+=scale*da; g+=scale*dg; previous=err;
  }
  return {};
}
}
}
}
