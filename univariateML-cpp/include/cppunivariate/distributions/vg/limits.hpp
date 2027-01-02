// Suprema of the limiting laws of the variance-gamma likelihood, for
// comparison with finite fits. See the dossier, "Comparison with limits".
#pragma once
#include "../gamma/mle.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"
#include <algorithm>
#include <cmath>
#include <vector>

namespace cppunivariate {
namespace vg_detail {

typedef CPPUNIV_EXTENDED_REAL LimitReal;

struct LimitLaw {
  StopModel model=StopModel::None;
  std::vector<double> coef;   // threshold, shape, rate; or mean and sd
  double ll=-INFINITY;
  // Finite laws near this limit have a higher likelihood.
  bool improvable=false;
  // The supremum is known, but binary64 cannot place the threshold at its
  // distance from the nearest observation to six digits.
  bool unresolved_threshold=false;

  void check_threshold(double edge,LimitReal gap) {
    const LimitReal actual=std::abs(LimitReal(edge)-coef[0]);
    unresolved_threshold=!(std::abs(actual-gap)<=1e-6*gap);
  }
};

// The best gamma law to the right of a threshold, in units of the sample
// range from the observation nearest to the threshold. y holds the distances
// to that observation. Returns false when no threshold is admissible.
inline bool gamma_threshold(const std::vector<LimitReal>& y,double shape,LimitReal& offset) {
  // The threshold score is mean(u)*mean(1/u)-1=1/(shape-1) for u=y+offset.
  // The left side falls strictly from infinity to zero in the offset.
  const LimitReal target=1/(LimitReal(shape)-1);
  const auto excess=[&](LimitReal s) {
    LimitReal mean=0,total=0;
    for (auto v:y) mean+=v;
    mean/=y.size();
    for (auto v:y) total+=(v-mean)*((v-mean)/(v+s));
    return total/(y.size()*(mean+s));
  };
  LimitReal lo=-700,hi=700;
  if (!(excess(std::exp(lo))>target) || !(excess(std::exp(hi))<target)) return false;
  for (int i=0;i<80;++i) {
    const auto mid=(lo+hi)/2;
    if (excess(std::exp(mid))>target) lo=mid;
    else hi=mid;
  }
  offset=std::exp((lo+hi)/2);
  return offset>0 && std::isfinite(offset);
}

// One side of the sample: sign=1 puts the threshold below the data. mu and
// shape are NaN when free. At most one of them may be free.
inline LimitLaw gamma_side(span x,double shape,double mu,int sign) {
  LimitLaw r;
  double edge=x[0],far=x[0];
  for (double v:x) {
    edge=sign>0 ? std::min(edge,v) : std::max(edge,v);
    far=sign>0 ? std::max(far,v) : std::min(far,v);
  }
  const bool held=!std::isnan(mu);
  if (held && !(sign*(edge/2-mu/2)>0)) return r;
  const LimitReal half=sign*(LimitReal(far)/2-LimitReal(held ? mu : edge)/2);
  if (!(half>0)) return r;
  const int e=std::ilogb(half);
  std::vector<LimitReal> u;
  u.reserve(x.size());
  for (double v:x)
    u.push_back(std::scalbn(sign*(LimitReal(v)/2-LimitReal(held ? mu : edge)/2),-e));
  LimitReal offset=0;
  if (!held) {
    if (!(shape>1) || !gamma_threshold(u,shape,offset)) return r;
    for (auto& v:u) v+=offset;
  }
  const double n=x.size();
  LimitReal mean=0,logs=0;
  for (auto v:u) {mean+=v/n; logs+=std::log(v);}
  if (std::isnan(shape)) {
    std::vector<double> z(u.begin(),u.end());
    const auto fit=gamma_mle(span{z.data(),z.size()},1e-10,200);
    if (fit.status!=GammaStatus::Ok) return r;
    shape=fit.shape;
  }
  const LimitReal l=shape,rate=l/mean;
  const LimitReal unit=std::scalbn(LimitReal(1),e);
  const double threshold=held ? mu : double(edge-sign*2*offset*unit);
  // Order of the change when the other rate becomes finite: a location shift
  // at a held threshold, and a change of variance when the threshold is free.
  LimitReal change=0;
  for (auto v:u) {
    const auto slope=(l-1)/v-rate;
    change+=held ? slope : slope*slope-(l-1)/v/v;
  }
  r.improvable=change>0;
  r.ll=double(n*(l*std::log(rate)-libm::lgamma(l))+(l-1)*logs-n*l
      -n*(e+1)*std::log(LimitReal(2)));
  const double public_rate=double(rate/unit/2);
  if (!std::isfinite(r.ll) || !(public_rate>0) || !std::isfinite(public_rate) ||
      !std::isfinite(threshold)) return LimitLaw{};
  r.coef={threshold,double(l),public_rate};
  if (!held) r.check_threshold(edge,2*offset*unit);
  r.model=sign>0 ? StopModel::TranslatedGamma : StopModel::ReflectedGamma;
  return r;
}

// The normal limit of a growing index and alpha. Its mean is free when beta
// or mu is, and otherwise equals mu + beta * variance.
inline LimitLaw normal_limit(span x,double beta,double mu) {
  LimitLaw r;
  const double n=x.size();
  LimitReal top=0;
  for (double v:x) top=std::max(top,std::abs(LimitReal(v)));
  if (!(top>0)) return r;
  const int e=std::ilogb(top)+1;
  const bool held=!std::isnan(beta) && !std::isnan(mu);
  LimitReal center=held ? std::scalbn(LimitReal(mu),-e) : 0,square=0;
  if (!held) for (double v:x) center+=std::scalbn(LimitReal(v),-e)/n;
  for (double v:x) {
    const auto d=std::scalbn(LimitReal(v),-e)-center;
    square+=d*d/n;
  }
  LimitReal mean=center,variance=square,penalty=square;
  if (held) {
    const auto b=std::scalbn(LimitReal(beta),e);
    LimitReal first=0;
    for (double v:x) first+=(std::scalbn(LimitReal(v),-e)-center)/n;
    variance=2*square/(1+std::hypot(LimitReal(1),2*b*std::sqrt(square)));
    mean=center+b*variance;
    penalty=square-2*b*variance*first+b*b*variance*variance;
  }
  if (!(variance>0)) return r;
  r.coef={double(std::scalbn(mean,e)),double(std::scalbn(std::sqrt(variance),e))};
  r.ll=double(-n/2*(std::log(LimitReal(2)*3.141592653589793238462643383279502884L*variance)+penalty/variance)
      -n*e*std::log(LimitReal(2)));
  if (!std::isfinite(r.ll) || !std::isfinite(r.coef[0]) || !(r.coef[1]>0)) return LimitLaw{};
  r.model=StopModel::Norm;
  return r;
}

// The best limiting law compatible with the held coefficients. A gamma limit
// needs both rates free, and a normal limit needs a free index and alpha.
inline LimitLaw best_limit(span x,double lambda,double alpha,double beta,double mu) {
  LimitLaw best;
  const auto consider=[&](const LimitLaw& law) {if (law.ll>best.ll) best=law;};
  if (!std::isnan(alpha)) return best;
  if (std::isnan(beta) && (!std::isnan(lambda) || !std::isnan(mu)))
    for (int sign:{1,-1}) consider(gamma_side(x,lambda,mu,sign));
  if (std::isnan(lambda)) consider(normal_limit(x,beta,mu));
  return best;
}

} // namespace vg_detail
} // namespace cppunivariate
