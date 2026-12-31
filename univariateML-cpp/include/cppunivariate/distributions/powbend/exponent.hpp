#pragma once
#include "lattice.hpp"

namespace cppunivariate {
namespace power_lattice {

// A conditional family in s has score E[log(k+v)]-sample_mean,
// strictly decreasing with derivative -Var(log(k+v)). Keep a signed
// enclosure, including both endpoint means for the outer cutoff solve.
struct Exponent {
  Real s=NAN, lo=NAN, hi=NAN;
  Moments at, left, right;
  int steps=0;
  bool exhausted=false;
};

template<Need need>
inline Exponent solve_s(Law law, Real top, Real base, Real target, Real tol, int maxit) {
  Exponent ret;
  const auto at=[&](Real s) {
    return sum<need>({s,law.omega,law.v},1,top,base);
  };
  Real step=need==Need::Shift ? 1/std::log1p((top-1)/(1+law.v)) :
                                      std::max(Real(1),std::sqrt(law.omega*base));
  Real s=-law.omega*base, lo=-INFINITY, hi=INFINITY;
  const Real eps=std::numeric_limits<Real>::epsilon();
  for (int it=1; it<=maxit; ++it) {
    ret.steps=it;
    const Moments m=at(s);
    const Real score=m.logx-target, var=m.log2-m.logx*m.logx;
    if (!std::isfinite(score)) return ret;
    if (score>0) lo=s; else hi=s;
    const Real width=std::max(Real(1),std::abs(s))*tol;
    const Real delta=var>0 ? score/var : Real(NAN);
    if (std::abs(delta)<width/8 || hi-lo<width/4) {
      const Real centre=std::abs(delta)<width/8 ? s+delta : (lo+hi)/2;
      const Real a=centre-width/4, b=centre+width/4;
      const Moments f=at(a), g=at(b);
      const Real noise=8*eps*std::max(std::abs(target),std::sqrt(std::abs(m.log2)));
      if (f.logx-target>noise && target-g.logx>noise) {
        ret.s=centre; ret.lo=a; ret.hi=b;
        ret.left=f; ret.right=g; ret.at=at(centre);
        return ret;
      }
      // A near-flat score can round to zero over many adjacent doubles.
      // Never infer the location of the root from a rounded zero alone.
      if (score==0 || hi-lo<width/4) return ret;
    }
    if (std::isfinite(lo) && std::isfinite(hi)) {
      const Real trial=s+delta;
      s=trial>lo && trial<hi ? trial : lo+(hi-lo)/2;
    } else {
      s+=score>0 ? step : -step;
      step*=2;
    }
    if (!std::isfinite(s)) return ret;
  }
  ret.exhausted=true;
  return ret;
}

} // namespace power_lattice
} // namespace cppunivariate
