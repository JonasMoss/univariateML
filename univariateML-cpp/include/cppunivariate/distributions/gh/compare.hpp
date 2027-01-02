// Limiting laws that compete with a finite generalized hyperbolic fit when
// the scale is free. See the dossier, "Comparison with limits".
#pragma once
#include "likelihood.hpp"
#include "../gig/mle.hpp"
#include "../vg/mle.hpp"
#include <vector>

namespace cppunivariate {
namespace gh_detail {

struct Rival {
  vg_detail::LimitLaw law;
  // Finite points approaching the limit, in sample units. A search runs from
  // the starts. The probes lie nearer and are only evaluated. One above the
  // limit shows that the limit is not the supremum.
  std::vector<Point> starts, probes;
};

// The best GIG law on one side of a threshold, held or profiled. y holds
// standardized data and m the standardized threshold, NaN when free.
inline Rival gig_side(const std::vector<Real>& y,double lambda,Real m,int sign,
                      Real center,Real unit) {
  Rival r;
  const std::size_t n=y.size();
  Real edge=INFINITY;
  for (auto v:y) edge=std::min(edge,sign*v);
  std::vector<double> z(n);
  GigResult fit;
  // Change of the profile likelihood as the threshold moves away.
  Real slope=NAN;
  const auto profile=[&](Real log_offset) {
    const Real shift=std::isnan(m) ? std::exp(log_offset)-edge : -sign*m;
    for (std::size_t i=0;i<n;++i) z[i]=double(sign*y[i]+shift);
    fit=gig_mle(span{z.data(),n},lambda,NAN,NAN,1e-10,200);
    const bool usable=fit.status==GigStatus::Ok;
    slope=0;
    if (usable) for (double v:z) slope+=(fit.lambda-1)/Real(v)+Real(fit.chi)/2/v/v-Real(fit.psi)/2;
    return usable ? Real(fit.logLik) : Real(-INFINITY);
  };
  Real offset=0;
  if (std::isnan(m)) {
    Real best=-INFINITY;
    const Real step=.5;
    for (int i=-24;i<=12;++i) {
      const Real v=profile(i*step);
      if (v>best) {best=v; offset=i*step;}
    }
    if (!std::isfinite(best) || offset>=12*step) return r;
    Real lo=offset-step,hi=offset+step;
    for (int i=0;i<45;++i) {
      const Real mid=(lo+hi)/2;
      if (!std::isfinite(profile(mid))) return r;
      if (slope>0) lo=mid;
      else hi=mid;
    }
    offset=(lo+hi)/2;
  } else if (!(edge-sign*m>0)) return r;
  const Real value=profile(offset);
  if (!std::isfinite(value)) return r;
  const Real gap=std::isnan(m) ? std::exp(offset) : edge-sign*m;
  const Real threshold=std::isnan(m) ? sign*(edge-gap) : m;
  auto& law=r.law;
  law.ll=double(value-n*std::log(unit));
  law.model=sign>0 ? StopModel::TranslatedGig : StopModel::ReflectedGig;
  law.coef={double(center+unit*threshold),fit.lambda,double(fit.chi*unit),double(fit.psi/unit)};
  law.check_threshold(double(center+unit*sign*edge),unit*gap);
  for (Real big:{10,100,1000,10000})
    (big<=100 ? r.starts : r.probes).push_back(
        {{fit.lambda,std::sqrt(big*(big+fit.psi)),sign*big,std::sqrt(fit.chi/big),threshold}});
  return r;
}

// Every limit applies with its own held coefficients only.
inline std::vector<Rival> rivals(span x,const std::vector<Real>& y,Real center,Real unit,
                                 double lambda,double alpha,double beta,double delta,double mu) {
  std::vector<Rival> all;
  if (!std::isnan(delta)) return all;
  const Real m=std::isnan(mu) ? Real(NAN) : (mu-center)/unit;
  if (std::isnan(alpha)) {
    Rival r;
    r.law=vg_detail::normal_limit(x,beta,mu);
    if (!r.law.coef.empty() && std::isnan(beta) && std::isnan(mu)) {
      // A mixing law with squared coefficient of variation e and drift c gives
      // a normal law with a skewness of order sqrt(e) to either side.
      Real third=0;
      for (auto v:y) third+=v*v*v;
      const int sign=third<0 ? -1 : 1;
      for (Real omega:{100.L,10000.L}) {
        const Real w=.5,drift=sign*std::sqrt(omega*w)/w;   // half the variance
        const Real gamma=std::sqrt(omega/w),delta0=std::sqrt(omega*w);
        r.probes.push_back({{std::isnan(lambda) ? Real(1) : Real(lambda),
                             std::hypot(gamma,drift),drift,delta0,-drift*w}});
      }
    }
    all.push_back(r);
  }
  if (std::isnan(lambda) || lambda>.5 || (lambda>0 && !std::isnan(mu))) {
    const auto fit=vg_mle(x,lambda,alpha,beta,mu);
    if (fit.status==VgStatus::Ok) {
      Rival r;
      r.law.model=StopModel::VarianceGamma;
      r.law.coef={fit.lambda,fit.alpha,fit.beta,fit.mu};
      r.law.ll=fit.logLik;
      for (Real d:{.3L,.03L})
        r.starts.push_back({{fit.lambda,fit.alpha*unit,fit.beta*unit,d,(fit.mu-center)/unit}});
      all.push_back(r);
    }
  }
  if (std::isnan(alpha) && std::isnan(beta)) for (int sign:{1,-1}) {
    Rival r;
    r.law=std::isnan(lambda) || lambda>0 ? vg_detail::gamma_side(x,lambda,mu,sign) : vg_detail::LimitLaw{};
    if (std::isfinite(r.law.ll)) {
      if (!r.law.coef.empty()) for (Real big:{10,100}) {
        const Real rate=r.law.coef[2]*unit;
        r.starts.push_back({{r.law.coef[1],std::sqrt(big*(big+2*rate)),sign*big,
                             Real(.03),(r.law.coef[0]-center)/unit}});
      }
      all.push_back(r);
    }
    all.push_back(gig_side(y,lambda,m,sign,center,unit));
  }
  return all;
}

} // namespace gh_detail
} // namespace cppunivariate
