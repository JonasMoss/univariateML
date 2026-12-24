#pragma once
#include <string_view>
#include "../../core/outcome.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/precision.hpp"
#include "../../core/span.hpp"
#include "../../core/stop_detail.hpp"
#include "../../special/tails.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate {
namespace distributions {
inline double dgpd(double x, double mu, double sigma, double xi, bool log); // dpqr.hpp
}
inline constexpr double kGpdXiLower = -1.0;

enum class GpdStatus { Ok, InvalidData, InvalidShape, IterationFailure, FreeThreshold, Unbounded };
enum class GpdCertificateFailure { None, Budget, Arithmetic, Tie, ThresholdCollapse };
struct GpdResult {
  double mu, sigma, xi, logLik;
  int iterations;
  GpdStatus status; unsigned restricted = 0;
  GpdCertificateFailure certificate_failure = GpdCertificateFailure::None;
  StopDetail stop_detail{};
  MaximizerSet maximizers{};
};
// log1p(xi*z)/xi, including the interior exponential member.
inline double gpd_log_ratio(double z, double xi) {
  const double v = xi*z;
  if (std::abs(v) < 1e-5)
    return z*(1-v/2+v*v/3-v*v*v/4+v*v*v*v/5);
  return std::log1p(v)/xi;
}
inline double gpd_loglik(span y, double sigma, double xi) {
  if (!(sigma>0)) return -std::numeric_limits<double>::infinity();
  if (xi == -1) {
    for (double v:y) if (v>sigma) return -std::numeric_limits<double>::infinity();
    return -static_cast<double>(y.size())*std::log(sigma);
  }
  double ll = -static_cast<double>(y.size())*std::log(sigma);
  for (double v : y) {
    if (!(sigma > 0) || !(1+xi*(v/sigma) > 0))
      return -std::numeric_limits<double>::infinity();
    ll -= (1+xi)*gpd_log_ratio(v/sigma, xi);
  }
  return ll;
}
// Whether dgpd supports the observation x on its closed uniform member.
inline bool gpd_uniform_covers(double x, double mu, double sigma) {
  return x==mu+sigma || special::support_residual(x,mu,sigma,-1)>=0;
}
// The uniform scale is the exact excess of the largest observation. When
// the subtraction rounds down past it, the next double is the smallest
// scale whose density covers the sample.
inline double gpd_uniform_scale(double largest, double mu) {
  const double sigma=largest-mu;
  return gpd_uniform_covers(largest,mu,sigma) ? sigma
      : std::nextafter(sigma,std::numeric_limits<double>::infinity());
}
// For fixed xi > -1 the scale score is strictly decreasing in sigma
// after multiplication by sigma: (1+xi)*mean(y/(sigma+xi*y))-1.
inline GpdResult gpd_scale(span y, double mu, double xi, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  double M=0;
  for(double v:y)M=std::max(M,v);
  auto failure=[&](int work) {
    GpdResult out{mu,NAN,xi,NAN,work,GpdStatus::IterationFailure};
    out.certificate_failure=GpdCertificateFailure::Arithmetic;
    const double candidate=gpd_loglik(y,M,xi);
    out.stop_detail.loglik_lower=candidate;
    out.stop_detail.loglik_upper=INFINITY;
    if(std::isfinite(candidate))out.stop_detail.candidates.push_back({{mu,M,xi},candidate,candidate});
    return out;
  };
  if(!(M>0))return failure(0);
  double m=0,mean_correction=0;
  for(double v:y) {
    const double term=(v/M)/y.size()-mean_correction,total=m+term;
    mean_correction=(total-m)-term;m=total;
  }
  if(xi==-1)return {mu,M,xi,gpd_loglik(y,M,xi),0,GpdStatus::Ok};
  if(xi==0) {
    const double scale=M*m,ll=gpd_loglik(y,scale,xi);
    if(!(scale>0) || !std::isfinite(scale) || !std::isfinite(ll) ||
        std::abs(scale/M-m)>1e-8*m)return failure(0);
    return {mu,scale,xi,ll,0,GpdStatus::Ok};
  }
  // Work in max-excess units, so scale bracketing cannot overflow merely
  // because the input was rescaled. Score signs remain conditional on the
  // stated binary64 allowance; ambiguous comparisons stop.
  double lo=std::max(0.,-xi),hi=std::max(1.,2*lo);
  const double eta=512*std::numeric_limits<double>::epsilon()*(1+std::log(y.size()+1.));
  auto score=[&](double scale) {
    CPPUNIV_EXTENDED_REAL value=0,correction=0;
    for(double v:y) {
      if(v==0)continue;
      const CPPUNIV_EXTENDED_REAL r=static_cast<CPPUNIV_EXTENDED_REAL>(v)/M;
      const CPPUNIV_EXTENDED_REAL term=(1+static_cast<CPPUNIV_EXTENDED_REAL>(xi))*r/(scale+static_cast<CPPUNIV_EXTENDED_REAL>(xi)*r)/y.size()-correction;
      const CPPUNIV_EXTENDED_REAL total=value+term;
      correction=(total-value)-term;value=total;
    }
    return static_cast<double>(value)-1;
  };
  int work=0;
  while(std::isfinite(hi) && score(hi)>=-eta && work<maxit){hi*=2;++work;}
  if(!std::isfinite(hi) || !(score(hi)<-eta))return failure(work);
  const double target=std::min(tol,1e-8);
  for(;work<maxit;++work) {
    const double mid=lo+(hi-lo)/2,value=score(mid);
    if(value>eta)lo=mid;
    else if(value<-eta)hi=mid;
    else {
      bool signed_box=false;
      double radius=std::max(2e-12,8*eta)*mid;
      for(int k=0;k<maxit;++k,radius*=2) {
        const double l=mid-radius,h=mid+radius;
        if(l<=lo || h>=hi)break;
        if(score(l)>eta && score(h)<-eta){lo=l;hi=h;signed_box=true;break;}
      }
      if(!signed_box)return failure(work);
      // The enclosure certifies coefficients to 1e-7 relative accuracy;
      // tighten the representative independently below.
      if(hi-lo<=1e-7*mid)break;
    }
    if(hi-lo<=1e-8*hi)break;
  }
  if(work>=maxit) {
    auto out=failure(work);out.certificate_failure=GpdCertificateFailure::Budget;return out;
  }
  double center=(lo+hi)/2;
  // Nominate a more accurate representative inside the signed enclosure.
  double l=lo,h=hi;
  for(int k=0;k<maxit && h-l>target*h;++k) {
    center=(l+h)/2;
    if(score(center)>0)l=center;else h=center;
  }
  const double scale=M*((l+h)/2),ll=gpd_loglik(y,scale,xi);
  if(!(scale>0) || !std::isfinite(scale) || !std::isfinite(ll))return failure(work);
  if(std::abs(scale/M-(l+h)/2)>1e-8*((l+h)/2))return failure(work);
  return {mu,scale,xi,ll,work+1,GpdStatus::Ok};
}
} // namespace cppunivariate
#include "certificate.hpp"
namespace cppunivariate {
inline GpdResult gpd_excess_fit(span x, double tol, int maxit,
                         double mu, double xi, double sigma) {
  maxit = static_cast<int>(solver_budget(maxit));
  GpdResult bad{mu,0,xi,0,0,GpdStatus::InvalidData};
  if (x.size()==0 || !std::isfinite(mu) || !(tol>0) || !std::isfinite(tol) || maxit<1) return bad;
  std::vector<double> y;
  double M=0, minimum=std::numeric_limits<double>::infinity();
  for (double v : x) {
    const double z=v-mu;
    if (!(z>=0) || !std::isfinite(z)) return bad;
    y.push_back(z); M=std::max(M,z); minimum=std::min(minimum,z);
  }
  // At the closed threshold, positive-shape scale collapse has exponent
  // (n-k)/xi-k. With free shape any threshold tie permits this path.
  if(std::isnan(sigma)) {
    const double k=static_cast<double>(std::count(y.begin(),y.end(),0.0));
    if(M==0 || (k>0 && (std::isnan(xi) || (xi>0 && xi*k>=y.size()-k)))) {
      bad.certificate_failure=GpdCertificateFailure::ThresholdCollapse;
      bad.stop_detail.loglik_upper=INFINITY;
      if(M>0 && !std::isnan(xi) && xi>0 && xi*k==y.size()-k) {
        double limit=0;
        for(double v:y)if(v>0)limit-=(1+1/xi)*(std::log(xi)+std::log(v));
        bad.stop_detail.loglik_upper=limit;
        bad.stop_detail.limit_loglik=limit;
      }
      return bad;
    }
  }
  const span ys{y.data(),y.size()};
  if(!std::isnan(sigma)) {
    if(!(sigma>0) || !std::isfinite(sigma)) return bad;
    if(!std::isnan(xi)) {
      if(!std::isfinite(xi)) {bad.status=GpdStatus::InvalidShape;return bad;}
      const double ll=gpd_loglik(ys,sigma,xi);
      return {mu,sigma,xi,ll,0,std::isfinite(ll) ? GpdStatus::Ok : GpdStatus::InvalidData};
    }
    return gpd_cert_detail::fit(ys,mu,tol,maxit,sigma);
  }
  if (!std::isnan(xi)) {
    if (!std::isfinite(xi) || xi < -1) { bad.status=GpdStatus::InvalidShape; return bad; }
    return gpd_scale(ys,mu,xi,tol,maxit);
  }
  return gpd_cert_detail::fit(ys,mu,tol,maxit);
}

// The excess fit works on rounded excesses. Restore the closed endpoint of
// its uniform member against the original observations.
inline GpdResult gpd_mle_impl(span x, double tol=1e-10, int maxit=200,
                         double mu=0, double xi=std::numeric_limits<double>::quiet_NaN(),
                         double sigma=std::numeric_limits<double>::quiet_NaN()) {
  auto r=gpd_excess_fit(x,tol,maxit,mu,xi,sigma);
  if(x.empty() || !std::isfinite(mu))return r;
  if(!std::isnan(sigma) && !std::isnan(xi)) {
    // Nothing is fitted. Rounded excesses can misplace an observation near a
    // finite endpoint, so evaluate the density itself.
    if(r.status!=GpdStatus::Ok && r.status!=GpdStatus::InvalidData)return r;
    if(!(sigma>0) || !std::isfinite(sigma) || !(tol>0) || !std::isfinite(tol) || maxit<1)return r;
    double ll=0;
    for(double v:x)ll+=distributions::dgpd(v,mu,sigma,xi,true);
    r.sigma=sigma;r.logLik=ll;
    r.status=std::isfinite(ll) ? GpdStatus::Ok : GpdStatus::InvalidData;
    return r;
  }
  const double largest=*std::max_element(x.begin(),x.end()), n=static_cast<double>(x.size());
  const double smallest=gpd_uniform_scale(largest,mu);
  if(!(smallest>0) || !std::isfinite(smallest))return r;
  const auto restore=[&](double& scale,double& shape) {
    if(shape!=kGpdXiLower || gpd_uniform_covers(largest,mu,scale))return false;
    if(std::isnan(sigma))scale=smallest;
    else {
      // The held scale is short of the excess by less than one spacing.
      // The nearest shapes above -1 move the endpoint past it.
      for(int j=0;j<4 && !(special::support_residual(largest,mu,scale,shape)>0);++j)
        shape=std::nextafter(shape,0.);
    }
    return true;
  };
  if(r.status==GpdStatus::Ok && restore(r.sigma,r.xi))
    r.logLik=-n*std::log(r.sigma);
  for(auto& c:r.stop_detail.candidates)
    if(c.model==StopModel::None && c.coef.size()==3)restore(c.coef[1],c.coef[2]);
  return r;
}

inline GpdResult gpd_mle(span x,double tol=1e-10,int maxit=200,double mu=0,double xi=std::numeric_limits<double>::quiet_NaN(),double sigma=std::numeric_limits<double>::quiet_NaN()) {
  maxit = static_cast<int>(solver_budget(maxit));
  if(!(tol>0) || !std::isfinite(tol) || maxit<1)return {mu,sigma,xi,NAN,0,GpdStatus::InvalidData};
  if(std::isnan(mu)) {
    if(!std::isnan(sigma)&&(!(sigma>0)||!std::isfinite(sigma)))return {mu,sigma,xi,NAN,0,GpdStatus::InvalidData};
    if(!std::isnan(xi)&&(!std::isfinite(xi)||(xi< -1&&std::isnan(sigma))))return {mu,sigma,xi,NAN,0,GpdStatus::InvalidShape};
    if(x.empty())return {mu,sigma,xi,NAN,0,GpdStatus::InvalidData};
    for(double v:x)if(!std::isfinite(v))return {mu,sigma,xi,NAN,0,GpdStatus::InvalidData};
    const double value=x[0];
    if(!std::isnan(sigma) && (std::isnan(xi) || xi==-1) &&
        std::all_of(x.begin(),x.end(),[&](double v){return v==value;})) {
      const double ll=-static_cast<double>(x.size())*std::log(sigma);
      const bool free_shape=std::isnan(xi);
      GpdResult out{value,sigma,free_shape ? 0. : -1.,ll,0,GpdStatus::Ok};
      if(!free_shape) {
        // Prefer an interior translation. When the span rounds to sigma,
        // recover the sign of the subtraction error to check closed support.
        const auto covers=[&](double threshold) {
          if(!std::isfinite(threshold) || threshold>=value)return false;
          const double width=value-threshold;
          if(width!=sigma)return width<sigma;
          const double shift=width-value;
          return (value-(width-shift))-(threshold+shift)<=0;
        };
        double witness_mu=value-sigma/2;
        if(!covers(witness_mu))witness_mu=std::nextafter(value,-INFINITY);
        if(!covers(witness_mu)) {
          out.status=GpdStatus::IterationFailure;
          out.stop_detail.accuracy_stop=AccuracyStop::Conditioning;
          return out;
        }
        // Reflecting the uniform member fixes the centred threshold.
        out.mu=witness_mu;
      }
      auto& set = out.maximizers;
      set.dimension = 3;
      Box uniform;
      const double endpoint = value - sigma;
      uniform.axes[0] = interval(endpoint, value, std::isfinite(endpoint), true);
      if (std::isfinite(endpoint)) {
        const double shift = endpoint - value;
        uniform.axes[0].range.lower_rounded =
            (value - (endpoint - shift)) - (sigma + shift) != 0;
      } else uniform.axes[0].range.lower_rounded = true;
      uniform.axes[1] = fixed(sigma);
      uniform.axes[2] = fixed(-1);
      if (set.add_box(uniform) != MaxsetStatus::Ok) out.status = GpdStatus::IterationFailure;
      if (free_shape) {
        Box at_observation = uniform;
        at_observation.axes[0] = fixed(value);
        at_observation.axes[2] = interval(-1, maxset_inf, true, false);
        if (set.add_box(at_observation) != MaxsetStatus::Ok) out.status = GpdStatus::IterationFailure;
      }
      return out;
    }
    return {mu,sigma,xi,NAN,0,std::isnan(sigma)&&std::isnan(xi)?GpdStatus::Unbounded:GpdStatus::FreeThreshold};
  }
  constexpr double method_floor=4*std::numeric_limits<double>::epsilon();
  auto r=gpd_mle_impl(x,std::max(tol,method_floor),maxit,mu,xi,sigma);
  // The binary64 profile score may round to zero even when its root is
  // between representable coefficients. Retain the finite supported solve.
  if (r.status==GpdStatus::Ok && tol<method_floor &&
      r.iterations>0 && r.xi!=kGpdXiLower) {
    r.status=GpdStatus::IterationFailure;
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=method_floor;
    record_accuracy(r,tol,{r.mu,r.sigma,r.xi},
        {0,std::isnan(sigma)?r.sigma:0,std::isnan(xi)?std::max(1.,std::abs(r.xi)):0});
  }
  if(r.status==GpdStatus::Ok && (std::isnan(xi)) && r.xi==kGpdXiLower) r.restricted|=16u;
  return r;
}
} // namespace cppunivariate

namespace cppunivariate {
inline bool family_point(const GpdResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) && c.coef[1] > 0;
}
// Tie candidates are certificate roots with likelihood bounds and the xi = -1
// floor on the restriction boundary; none is established as an accurate maximizer.
inline bool accurate_point(const GpdResult&, const FitCandidate&) { return false; }
inline FitOutcome outcome(const GpdResult& r) {
  if (r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)
    return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)
    return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.certificate_failure == GpdCertificateFailure::Budget) return FitOutcome::budget();
  if (r.certificate_failure == GpdCertificateFailure::Arithmetic) return FitOutcome::failure(OutcomeReason::Evaluation);
  if (r.certificate_failure == GpdCertificateFailure::Tie) return comparison_outcome_of(r);
  if (r.certificate_failure == GpdCertificateFailure::ThresholdCollapse) return std::isfinite(r.stop_detail.limit_loglik) ? FitOutcome::nonexistence(OutcomeReason::Unattained) : FitOutcome::nonexistence(OutcomeReason::Unbounded);
  switch (r.status) {
    case GpdStatus::Ok: return FitOutcome::estimate(true,r.maximizers.size == 0);
    case GpdStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case GpdStatus::FreeThreshold: return FitOutcome::failure(OutcomeReason::Unsupported);
    case GpdStatus::InvalidData: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case GpdStatus::InvalidShape: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case GpdStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
  }
  return {};
}
} // namespace cppunivariate
#include "dpqr.hpp"
