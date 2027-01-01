#pragma once
#include "../../core/libm.hpp"
#include "../norm/dpqr.hpp"
#include "../unif/dpqr.hpp"
#include "../hnorm/dpqr.hpp"
#include "../lnorm/dpqr.hpp"
#include "../pareto/dpqr.hpp"
#include "../../core/outcome.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/span.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate {
inline constexpr double kHtNuLower = 1.0;

enum class HtStatus { Ok, InvalidData, InvalidParameter, Unbounded, ScaleBoundary, NormalLimit, SearchFailure, IterationFailure, AccuracyFailure };
// `mu` defaults to NaN: `ht_mle_zero` and the search helpers below never set
// it (they operate on already-translated data); the public `ht_mle` entry
// point at the bottom of this file always fills it in before returning.
struct HtResult { double nu, sigma, logLik; int iterations; HtStatus status; unsigned restricted = 0; double mu = std::numeric_limits<double>::quiet_NaN();  StopDetail stop_detail{}; bool budget_exhausted=false; bool singleton_proved = false; };
namespace ht_detail {
constexpr double inf = std::numeric_limits<double>::infinity();
inline double log_mode(double nu) {
  // Preserve the moderate-shape profile's rounding (its value search has
  // likelihood plateaus); use the stable shared ratio on the large-df path.
  if (nu < 128.0)
    return libm::lgamma((nu+1)/2)-libm::lgamma(nu/2)
        -0.5*(std::log(std::acos(-1.0))+std::log(nu));
  return special::log_t_mode(nu);
}
inline double softplus(double z) { return std::max(z,0.0)+std::log1p(libm::exp(-std::abs(z))); }
inline double logistic(double z) { return z >= 0 ? 1/(1+libm::exp(-z)) : libm::exp(z)/(1+libm::exp(z)); }
// All scale computations use log distances: finite data need not have finite squares.
inline double profile(span x, double nu, double &ls, bool fixed_scale) {
  const double n = static_cast<double>(x.size());
  const double ln = std::log(nu);
  if (!fixed_scale) {
    double lo = inf, hi = -inf;
    for (double v : x) if (v > 0) { lo = std::min(lo,std::log(v)); hi = std::max(hi,std::log(v)); }
    auto score = [&](double u) {
      double h = -n;
      for (double v : x) if (v > 0) h += (nu+1)*logistic(2*(std::log(v)-u)-ln);
      return h;
    };
    lo -= 1+0.5*std::abs(ln); hi += 1+0.5*std::abs(ln);
    for (int i=0; i<1024 && score(lo)<=0; ++i) lo -= 2;
    for (int i=0; i<1024 && score(hi)>=0; ++i) hi += 2;
    for (int i=0; i<120; ++i) {
      const double mid = (lo+hi)/2;
      if (score(mid)>0) lo=mid; else hi=mid;
      if (hi-lo < 2e-14*(1+std::abs(mid))) break;
    }
    ls = (lo+hi)/2;
  }
  double ll = n*(std::log(2.0)+log_mode(nu)-ls);
  for (double v : x) if (v>0) ll -= 0.5*(nu+1)*softplus(2*(std::log(v)-ls)-ln);
  return ll;
}
inline double normal(span x, double &ls, bool fixed_scale) {
  double m=0; for (double v:x) m=std::max(m,v);
  if (!fixed_scale) {
    double ss=0; for(double v:x) ss+=(v/m)*(v/m);
    ls=std::log(m)+0.5*std::log(ss/static_cast<double>(x.size()));
  }
  double ll=static_cast<double>(x.size())*(0.5*std::log(2/std::acos(-1.0))-ls);
  for(double v:x) if(v>0) ll-=0.5*libm::exp(2*(std::log(v)-ls));
  return ll;
}
} // namespace ht_detail

// Fixed-endpoint engine, also used when nu itself is held. A held mu
// exempts the free shape from the translated-model restriction. Exact
// ties still need the sample-dependent collapse diagnostics below.
namespace ht_detail {
inline HtResult ht_mle_zero_legacy(span x, double held_nu = std::numeric_limits<double>::quiet_NaN(),
                       double held_sigma = std::numeric_limits<double>::quiet_NaN()) {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const bool fn=!std::isnan(held_nu), fs=!std::isnan(held_sigma);
  if ((fn && (!(held_nu>0)||!std::isfinite(held_nu))) ||
      (fs && (!(held_sigma>0)||!std::isfinite(held_sigma))))
    return {nan,nan,nan,0,HtStatus::InvalidParameter};
  if(x.size()==0) return {nan,nan,nan,0,HtStatus::InvalidData};
  double k=0;
  for(double v:x) { if(!std::isfinite(v)||v<0) return {nan,nan,nan,0,HtStatus::InvalidData}; if(v==0) ++k; }
  const double n=static_cast<double>(x.size());
  if(!fs && k>0) {
    if(!fn || held_nu*(n-k)<k) return {nan,nan,nan,0,HtStatus::Unbounded};
    if(held_nu*(n-k)==k) return {held_nu,0,nan,0,HtStatus::ScaleBoundary};
  }
  double ls=fs ? std::log(held_sigma) : 0;
  if(fn) {
    const double ll=ht_detail::profile(x,held_nu,ls,fs);
    const double sigma=fs ? held_sigma : libm::exp(ls);
    return {held_nu,sigma,ll,0, std::isfinite(ll)&&sigma>0&&std::isfinite(sigma) ? HtStatus::Ok : HtStatus::SearchFailure};
  }
  const double normal_ll=ht_detail::normal(x,ls,fs);
  const double normal_ls=ls;
  double best=-ht_detail::inf, best_t=0, best_ls=ls;
  auto value = [&](double t) {
    double u=fs ? std::log(held_sigma) : 0;
    const double ll=ht_detail::profile(x,libm::exp(t),u,fs);
    if(ll>best) {best=ll;best_t=t;best_ls=u;}
    return ll;
  };
  // nu -> 0 cannot win: for x>0, f(x) <= exp(log_mode(nu))*2/x *
  // (1+1/nu)^(-(nu+1)/2). At zero with fixed scale use its mode.
  // These pointwise maxima bound every scale profile, and vanish as nu -> 0.
  const double benchmark=std::max(normal_ll,value(0.0));
  double lower=-4;
  for(int j=0;j<180;++j) {
    const double nu=libm::exp(lower);
    double bound=0;
    for(double v:x) bound+= v>0 ? std::log(2.0)+ht_detail::log_mode(nu)-std::log(v)
        -0.5*(nu+1)*std::log1p(1/nu) : std::log(2.0)+ht_detail::log_mode(nu)-std::log(held_sigma);
    if(bound<benchmark-1) break;
    lower-=4;
  }
  // Global grid in log nu (equivalently log eta), refining EVERY local maximum.
  // Large-nu values are compared with the exact normal face, never returned as a cap.
  const double upper=std::log(1e8), step=0.125;
  const int count=static_cast<int>(std::ceil((upper-lower)/step));
  const double delta=(upper-lower)/count;
  std::vector<double> grid(count+1);
  for(int j=0;j<=count;++j) grid[j]=value(lower+j*delta);
  const double ratio=(std::sqrt(5.0)-1)/2;
  for(int j=1;j<count;++j) if(grid[j]>=grid[j-1] && grid[j]>=grid[j+1]) {
    double a=lower+(j-1)*delta,b=lower+(j+1)*delta;
    double l=b-ratio*(b-a),r=a+ratio*(b-a),fl=value(l),fr=value(r);
    for(int it=0;it<70;++it) {
      if(fl>fr) {b=r;r=l;fr=fl;l=b-ratio*(b-a);fl=value(l);}
      else {a=l;l=r;fl=fr;r=a+ratio*(b-a);fr=value(r);}
    }
  }
  if(normal_ll>=best-1e-8*n) return {ht_detail::inf,libm::exp(normal_ls),normal_ll,count,HtStatus::NormalLimit};
  if(best_t>=upper-delta || best_t<=lower+delta || !std::isfinite(best) ||
      !(libm::exp(best_ls)>0) || !std::isfinite(libm::exp(best_ls)))
    return {libm::exp(best_t),libm::exp(best_ls),best,count,HtStatus::SearchFailure};
  return {libm::exp(best_t),fs?held_sigma:libm::exp(best_ls),best,count,HtStatus::Ok};
}
} // namespace ht_detail

namespace ht_detail {
// Free endpoint: search the free shape on [1, infinity), comparing the
// exact half-normal face and (for a free scale at 2k=n) the scale-zero face.
inline HtResult free_threshold_search(span y, double held_sigma) {
  const bool fs = !std::isnan(held_sigma);
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double n = static_cast<double>(y.size());
  double k = 0.0;
  for (double v : y) if (v == 0.0) ++k;
  if (!fs && 2.0*k > n) return {nan, nan, nan, 0, HtStatus::Unbounded};
  const bool tie = !fs && (2.0*k == n);
  double normal_ls = fs ? std::log(held_sigma) : 0.0;
  const double normal_ll = normal(y, normal_ls, fs);
  double boundary_ll = -inf;
  if (tie) {
    double sum_log_pos = 0.0;
    for (double v : y) if (v > 0.0) sum_log_pos += std::log(v);
    // nu = 1 (half-Cauchy), sigma -> 0 limit at the exact break-even tie.
    boundary_ll = n*std::log(2.0/std::acos(-1.0)) - 2.0*sum_log_pos;
  }
  double best=-inf, best_t=0.0, best_ls=0.0;
  auto value = [&](double t) {
    double u = fs ? std::log(held_sigma) : 0.0;
    const double ll = profile(y, libm::exp(t), u, fs);
    if (ll > best) { best = ll; best_t = t; best_ls = u; }
    return ll;
  };
  // Away from the exact tie, nu = 1 itself is an ordinary, safely evaluable
  // search point (existence holds strictly above the break-even nu*). At
  // the tie, nudge above 1 and rely on the explicit boundary value instead.
  const double lower = tie ? std::log1p(1e-9) : 0.0;
  const double upper=std::log(1e8), step=0.125;
  const int count=static_cast<int>(std::ceil((upper-lower)/step));
  const double delta=(upper-lower)/count;
  std::vector<double> grid(count+1);
  for(int j=0;j<=count;++j) grid[j]=value(lower+j*delta);
  const double ratio=(std::sqrt(5.0)-1)/2;
  for(int j=1;j<count;++j) if(grid[j]>=grid[j-1] && grid[j]>=grid[j+1]) {
    double a=lower+(j-1)*delta,b=lower+(j+1)*delta;
    double l=b-ratio*(b-a),r=a+ratio*(b-a),fl=value(l),fr=value(r);
    for(int it=0;it<70;++it) {
      if(fl>fr) {b=r;r=l;fr=fl;l=b-ratio*(b-a);fl=value(l);}
      else {a=l;l=r;fl=fr;r=a+ratio*(b-a);fr=value(r);}
    }
  }
  const double tol=1e-8*n;
  const double challenger=std::max(best,boundary_ll);
  if(normal_ll>=challenger-tol) return {inf,libm::exp(normal_ls),normal_ll,count,HtStatus::NormalLimit};
  if(tie && boundary_ll>=best-tol) return {1.0,0.0,nan,count,HtStatus::ScaleBoundary};
  if(best_t>=upper-delta || !std::isfinite(best) || !(libm::exp(best_ls)>0) || !std::isfinite(libm::exp(best_ls)))
    return {libm::exp(best_t),libm::exp(best_ls),best,count,HtStatus::SearchFailure};
  HtResult r{libm::exp(best_t),fs ? held_sigma : libm::exp(best_ls),best,count,HtStatus::Ok};
  // Landing exactly on the restriction's lower edge (only possible when not
  // at the tie, whose interior search starts strictly above 1) means the
  // restriction, not an interior score, picked this nu.
  if(!tie && best_t==lower) r.restricted|=4u;
  if(r.status==HtStatus::NormalLimit)r.stop_detail=limit_detail({std::isfinite(r.mu)?r.mu:0,r.sigma},r.logLik,StopModel::Hnorm);
  return r;
}
} // namespace ht_detail

#include "cert.hpp"

inline HtResult ht_mle_zero(span x, double held_nu = std::numeric_limits<double>::quiet_NaN(),
                            double held_sigma = std::numeric_limits<double>::quiet_NaN()) {
  HtResult r = ht_detail::ht_mle_zero_legacy(x, held_nu, held_sigma);
  if (std::isnan(held_nu) && (r.status == HtStatus::Ok || r.status == HtStatus::NormalLimit ||
                              r.status == HtStatus::ScaleBoundary || r.status == HtStatus::SearchFailure))
    r = ht_detail::certified_search(x, held_sigma, false, r);
  if(r.status==HtStatus::NormalLimit)r.stop_detail=limit_detail({std::isfinite(r.mu)?r.mu:0,r.sigma},r.logLik,StopModel::Hnorm);
  return r;
}

// NaN requests estimation. The free endpoint is exactly min(x); its
// free shape is restricted to nu>=1. Held nu values are preserved, while
// holding mu exempts free nu from the restriction.
inline HtResult ht_accuracy_search(span x, double mu, double nu, double sigma) {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  if (x.size() == 0) return {nan,nan,nan,0,HtStatus::InvalidData,0,nan};
  for (double v : x) if (!std::isfinite(v)) return {nan,nan,nan,0,HtStatus::InvalidData,0,nan};
  if (!std::isnan(sigma) && (!(sigma > 0) || !std::isfinite(sigma)))
    return {nan,nan,nan,0,HtStatus::InvalidParameter};
  const bool mu_free = std::isnan(mu);
  double mu_hat;
  if (mu_free) {
    mu_hat = *std::min_element(x.begin(), x.end());
  } else {
    if (!std::isfinite(mu)) return {nan,nan,nan,0,HtStatus::InvalidParameter,0,mu};
    mu_hat = mu;
    for (double v : x) if (v < mu_hat) return {nan,nan,nan,0,HtStatus::InvalidData,0,mu_hat};
  }
  std::vector<double> y(x.size());
  for (std::size_t i = 0; i < x.size(); ++i) y[i] = x[i] - mu_hat;
  HtResult r = (!mu_free || !std::isnan(nu))
      ? ht_detail::ht_mle_zero_legacy(span{y.data(), y.size()}, nu, sigma)
      : ht_detail::free_threshold_search(span{y.data(), y.size()}, sigma);
  if (std::isnan(nu) && (r.status == HtStatus::Ok || r.status == HtStatus::NormalLimit ||
                         r.status == HtStatus::ScaleBoundary || r.status == HtStatus::SearchFailure))
    r = ht_detail::certified_search(span{y.data(), y.size()}, sigma, mu_free, r);
  r.mu = mu_hat;
  for(auto& c:r.stop_detail.candidates)if(!c.coef.empty())c.coef[0]=mu_hat;
  if(r.status==HtStatus::NormalLimit)r.stop_detail=limit_detail({std::isfinite(r.mu)?r.mu:0,r.sigma},r.logLik,StopModel::Hnorm);
  return r;
}

} // namespace cppunivariate

#include "accuracy.hpp"
namespace cppunivariate {
inline HtResult ht_mle(span x,double mu,double nu,double sigma) {
  auto result = [&]() -> HtResult {
  auto r=ht_accuracy_search(x,mu,nu,sigma);
  if(r.status!=HtStatus::Ok)return r;
  r.singleton_proved=!std::isnan(nu);
  const double unit=r.sigma;
  std::array<double,3> q{{std::log(r.nu),0,0}};
  const std::array<bool,3> free{{std::isnan(nu)&&!(r.restricted&4u),std::isnan(sigma),false}};
  const auto objective=[&](const std::array<accuracy_detail::Jet,3>& z) {
    const auto df=accuracy_detail::exp(z[0]);
    const auto normalizer=accuracy_detail::Jet(x.size())*(ht_detail::mode_correction(df)-z[1]);
    accuracy_detail::JetSum terms;
    for(double v:x)if(v>r.mu) {
      const auto loga=accuracy_detail::Jet(2*std::log((static_cast<ExtendedReal>(v)-r.mu)/unit))-accuracy_detail::Jet(2)*z[1];
      const auto t=loga-z[0];
      if(t.v < -2.302585092994045684) {
        const auto ratio=accuracy_detail::exp(t);
        terms.add(-accuracy_detail::Jet(.5)*(accuracy_detail::exp(loga)+ratio+(df+accuracy_detail::Jet(1))*accuracy_detail::log1pmx(ratio)));
      } else terms.add(-accuracy_detail::Jet(.5)*(df+accuracy_detail::Jet(1))*accuracy_detail::softplus(t));
    }
    return normalizer+terms.value;
  };
  if(!accuracy_detail::polish(q,free,1e-10,200,objective,r.stop_detail)){r.status=HtStatus::SearchFailure;{if(r.nu>0 && r.sigma>0)record_accuracy(r,1e-10,{r.mu,r.nu,r.sigma},{0,std::isnan(nu)?r.nu:0,std::isnan(sigma)?r.sigma:0});else{r.stop_detail.accuracy_stop=AccuracyStop::None;r.stop_detail.attainable_tol=NAN;}}return r;}
  if(free[0])r.nu=libm::exp(q[0]);
  if(free[1])r.sigma=unit*libm::exp(q[1]);
  if(free[1]&&!accuracy_detail::scale_projection(r.sigma,unit,q[1],1e-10)){{r.status=HtStatus::AccuracyFailure;{if(r.nu>0 && r.sigma>0)record_accuracy(r,1e-10,{r.mu,r.nu,r.sigma},{0,std::isnan(nu)?r.nu:0,std::isnan(sigma)?r.sigma:0});else{r.stop_detail.accuracy_stop=AccuracyStop::None;r.stop_detail.attainable_tol=NAN;}}}return r;}
  std::vector<double> y;for(double v:x)y.push_back(v-r.mu);
  double logscale=std::log(r.sigma);r.logLik=ht_detail::profile({y.data(),y.size()},r.nu,logscale,true);
  return r;

  }();
  auto& detail=result.stop_detail;
  auto& coef=detail.limit_coef;
  if(coef.size()==2 && std::isfinite(detail.limit_loglik)) {
    if(detail.limit_model==StopModel::Unif && !x.empty()) {
      // Endpoints are public coordinates; round outwards to retain sample support.
      coef[0]=std::min(coef[0],*std::min_element(x.begin(),x.end()));
      coef[1]=std::max(coef[1],*std::max_element(x.begin(),x.end()));
    }
    double sum=0,carry=0;bool evaluated=true;
    for(double v:x) {
      double term=0;
      switch(detail.limit_model) {
        case StopModel::Norm:term=distributions::dnorm(v,coef[0],coef[1],true);break;
        case StopModel::Unif:term=distributions::dunif(v,coef[0],coef[1],true);break;
        case StopModel::Hnorm:term=distributions::dhnorm(v,coef[0],coef[1],true);break;
        case StopModel::Lnorm:term=distributions::dlnorm(v,coef[0],coef[1],true);break;
        case StopModel::Pareto:term=distributions::dpareto(v,coef[0],coef[1],true);break;
        default:evaluated=false;break;
      }
      term-=carry;const double next=sum+term;carry=(next-sum)-term;sum=next;
    }
    if(evaluated && detail.limit_model==StopModel::Hnorm && std::isfinite(sum)) {
      for(auto& candidate:detail.candidates) {
        if(candidate.model!=detail.limit_model || candidate.coef!=coef)continue;
        const double roundoff=16*std::numeric_limits<double>::epsilon()*(x.size()+std::abs(sum));
        if(sum<candidate.loglik_lower-roundoff || sum>candidate.loglik_upper+roundoff)
          candidate.loglik_lower=candidate.loglik_upper=sum;
      }
    }
    if(evaluated) {detail.limit_loglik=sum;
      if(!std::isfinite(sum))result.status=HtStatus::SearchFailure;}
  }
  return result;
}

inline FitOutcome outcome(const HtResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.budget_exhausted && r.status != HtStatus::Unbounded && r.status != HtStatus::ScaleBoundary && r.status != HtStatus::NormalLimit) return FitOutcome::budget();
  switch (r.status) {
    case HtStatus::Ok: return r.singleton_proved ? FitOutcome::singleton(true) : FitOutcome::unknown_cardinality(true);
    case HtStatus::InvalidData: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case HtStatus::InvalidParameter: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case HtStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case HtStatus::ScaleBoundary: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case HtStatus::NormalLimit: return FitOutcome::limit(false);
    case HtStatus::SearchFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case HtStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case HtStatus::AccuracyFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}


}
