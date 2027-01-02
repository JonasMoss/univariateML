#pragma once
#include "../../core/libm.hpp"
#include "likelihood.hpp"
#include "limits.hpp"
#include "compare.hpp"
#include "../nig/mle.hpp"
#include "../hyperbolic/mle.hpp"

namespace cppunivariate {

enum class GhStatus {
  Ok, Unbounded, Limit, InvalidInput, InvalidArgument, Unresolved,
  IterationFailure, NumericalFailure, Budget, TiltResolution
};

struct GhResult {
  double lambda=NAN, alpha=NAN, beta=NAN, delta=NAN, mu=NAN, logLik=NAN;
  int iterations=0;
  GhStatus status=GhStatus::NumericalFailure;
  StopDetail stop_detail;
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};

inline FitOutcome outcome(const GhResult& result) { return result.decision; }

namespace gh_detail {

// E W is the ratio of GIG partitions at successive orders. Evaluate
// both about their own log modes. Jensen applied to W and 1/W in
// the GIG moment recurrence brackets log E W by these two modes.
inline Real tilt_log_mean(double lambda,double alpha,double b,double delta) {
  const Real rate=log_gamma(alpha,b), scale=std::log(Real(delta));
  const auto prior=mixing(lambda,scale,rate), weighted=mixing(Real(lambda)+1,scale,rate);
  const Real gap=weighted.mode-prior.mode;
  const Real base=std::log(Real(b))+weighted.mode;
  if (std::abs(gap)<1e-14) return base;
  return base-prior.loss(gap)+std::log(weighted.normalizer()/prior.normalizer());
}

// The exact endpoint test has already proved an interior root. Bisect
// the increasing mean on its positive half, reflecting the answer.
inline GhStatus tilt_root(const TiltSample& sample,double lambda,double alpha,
                          double delta,int maxit,int& iterations,double& beta) {
  if (!sample.sign) { beta=0; return GhStatus::Ok; }
  const Real target=sample.log_mean();
  double lo=0, hi=alpha;
  Real below=-INFINITY, above=INFINITY;
  while (std::nextafter(lo,hi)<hi) {
    if (iterations>=solver_budget(maxit)) return GhStatus::IterationFailure;
    ++iterations;
    // Bisect exponents first for extremely disparate magnitudes.
    const int l=std::ilogb(lo>0 ? lo : std::numeric_limits<double>::denorm_min());
    const int h=std::ilogb(hi);
    const double b=h-l>4 ? std::ldexp(1.,l+(h-l)/2) : lo+(hi-lo)/2;
    const Real diff=tilt_log_mean(lambda,alpha,b,delta)-target;
    if (!std::isfinite(diff)) return GhStatus::NumericalFailure;
    if (diff==0) { beta=sample.sign*b; return GhStatus::Ok; }
    if (diff<0) { lo=b; below=diff; }
    else { hi=b; above=diff; }
  }
  // Never substitute the boundary for a finite maximum. Accept a
  // last interior double if its mean agrees to the method resolution.
  if (hi==alpha && below < -1e-12) return GhStatus::TiltResolution;
  beta=sample.sign*(-below<=above ? lo : hi);
  return GhStatus::Ok;
}

// At a held index 1 or -1/2 the corresponding existing fit is exact
// as a reduction, including its own certification and stop metadata.
template<class Result>
inline GhResult delegated(double lambda,const Result& fit) {
  GhResult r;
  r.lambda=lambda;
  r.alpha=fit.alpha; r.beta=fit.beta; r.delta=fit.delta; r.mu=fit.mu;
  r.logLik=fit.logLik;
  r.iterations=fit.iterations;
  r.stop_detail=fit.stop_detail;
  for (auto& c:r.stop_detail.candidates)
    if (c.model==StopModel::None && c.coef.size()==4) c.coef.insert(c.coef.begin(),lambda);
  r.decision=outcome(fit);
  switch (r.decision.kind) {
    case OutcomeKind::Estimate: r.status=GhStatus::Ok; break;
    case OutcomeKind::Limit: r.status=GhStatus::Limit; break;
    case OutcomeKind::Nonexistence: r.status=GhStatus::Unbounded; break;
    case OutcomeKind::Budget: r.status=GhStatus::Budget; break;
    case OutcomeKind::Failure:
      if (r.decision.reason==OutcomeReason::NoConvergence) r.status=GhStatus::IterationFailure;
      if (r.decision.reason==OutcomeReason::Unresolved) r.status=GhStatus::Unresolved;
      break;
  }
  return r;
}

// A spike at m tied observations dominates the other n-m factors
// for negative indices exactly when m+2*lambda*(n-m)>0 on this path.
inline bool spike(span x,double lambda,double mu) {
  // Rounding the product before adding m can turn a small positive
  // exponent into zero. Compare at the supplied binary64 index.
  const auto diverges=[&](std::size_t m) {
    return libm::fma(lambda,2.*double(x.size()-m),double(m))>0;
  };
  if (!std::isnan(mu)) {
    const auto m=std::count(x.begin(),x.end(),mu);
    return m && (std::isnan(lambda) || (lambda<=.5 && diverges(m)));
  }
  if (std::isnan(lambda) || (lambda>=0 && lambda<=.5)) return true;
  if (lambda>.5) return false;
  std::vector<double> sorted(x.begin(),x.end());
  std::sort(sorted.begin(),sorted.end());
  std::size_t m=1, run=1;
  for (std::size_t i=1;i<x.size();++i) {
    run=sorted[i]==sorted[i-1] ? run+1 : 1;
    m=std::max(m,run);
  }
  return diverges(m);
}

} // namespace gh_detail

inline GhResult gh_mle(span x,double lambda=NAN,double alpha=NAN,double beta=NAN,
                       double delta=NAN,double mu=NAN,double tol=1e-10,int maxit=200) {
  namespace g=gh_detail;
  GhResult r;
  const auto fail=[&](GhStatus s,OutcomeReason why) {
    r.status=s;
    r.decision=why==OutcomeReason::Unbounded ? FitOutcome::nonexistence(why)
                                            : FitOutcome::failure(why);
    return r;
  };
  const g::Mask free{{std::isnan(lambda),std::isnan(alpha),std::isnan(beta),
                      std::isnan(delta),std::isnan(mu)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(lambda) || std::isinf(alpha) || std::isinf(beta) || std::isinf(delta)
      || std::isinf(mu) || alpha<=0 || delta<=0 || alpha<=std::abs(beta)
      || (count && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(GhStatus::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(GhStatus::InvalidInput,OutcomeReason::InvalidInput);
  for (double v:x)
    if (!std::isfinite(v)) return fail(GhStatus::InvalidInput,OutcomeReason::InvalidInput);
  const std::size_t n=x.size();
  const auto spread=g::sample_scale(x);
  const g::Real center=spread.center;
  // A rounded variance can vanish even for distinct observations.
  const bool constant=std::all_of(x.begin(),x.end(),[&](double v){ return v==x[0]; });
  if (count && ((free[3] && g::spike(x,lambda,mu)) ||
      (free[3] && free[1] && free[2] && g::endpoint_spike(x,lambda,mu)) ||
      (constant && ((free[4] || mu==x[0]) && (free[1] || free[0]))) ||
      (constant && free[1] && free[2])))
    return fail(GhStatus::Unbounded,OutcomeReason::Unbounded);
  if (count && lambda==1)
    return g::delegated(lambda,hyperbolic_mle(x,alpha,beta,delta,mu,tol,maxit));
  if (count && lambda==-.5)
    return g::delegated(lambda,nig_mle(x,tol,maxit,alpha,beta,delta,mu));

  const bool tilt_only=count==1 && free[2];
  if (tilt_only) {
    const g::TiltSample sample(x,mu);
    const int side=sample.endpoint(lambda,alpha,delta);
    if (side) {
      // The log-variance kernel has a proper inverse gamma prior here.
      const double tilt=side*alpha;
      const g::Law law(lambda,alpha,tilt,delta);
      g::Real total=0;
      for (double v:x) {
        const auto y=special::two_word::sum(v,-mu);
        total+=law.log_density(y.high,y.low);
      }
      r.stop_detail=limit_detail({lambda,tilt,delta,mu},total,StopModel::GhSkewT);
      if (r.stop_detail.candidates.empty()) return r;
      r.status=GhStatus::Limit;
      r.decision=FitOutcome::limit();
      return r;
    }
    const auto status=g::tilt_root(sample,lambda,alpha,delta,maxit,r.iterations,beta);
    if (status==GhStatus::IterationFailure) return fail(status,OutcomeReason::NoConvergence);
    if (status!=GhStatus::Ok) return fail(status,OutcomeReason::Evaluation);
  }
  if (constant && free[3] && lambda>.5 && !free[1] &&
      (mu==x[0] || (free[4] && (free[2] || beta==0)))) {
    // At a central hit the conditional density decreases in W. With
    // both location and tilt free the symmetric center is a sharp bound.
    const double tilt=free[2] ? 0 : beta;
    const g::Law law(lambda,alpha,tilt,0);
    r.stop_detail=limit_detail({lambda,alpha,tilt,x[0]},n*law.log_density(0),
                               StopModel::VarianceGamma);
    if (r.stop_detail.candidates.empty()) return r;
    r.status=GhStatus::Limit;
    r.decision=FitOutcome::limit();
    return r;
  }

  if (count && !tilt_only) {
    const g::Real unit=constant ? (free[3] ? 1 : delta) : spread.sd;
    if (!(unit>0 && std::isfinite(unit))) return r;
    std::vector<g::Real> y;
    y.reserve(n);
    for (double v:x) y.push_back(constant ? (v-center)/unit : spread.standardize(v));
    g::Search search;
    const int cap=static_cast<int>(solver_budget(maxit));
    // In sample units match the log-variance mode to unit variance
    // and the corresponding conditional normal center to the sample mean.
    for (g::Real l : {g::Real(1),g::Real(-1),g::Real(3)}) {
      if (!free[0]) l=lambda;
      const g::Real d=free[3] ? 1 : delta/unit;
      const g::Real drift=free[4] ? 0 : (center-mu)/unit;
      const g::Real b=free[2] ? (free[1] ? drift :
          std::clamp(drift,-alpha*unit/2,alpha*unit/2)) : beta*unit;
      const g::Real a=free[1] ? std::hypot(b,std::sqrt(std::max(g::Real(1),d*d+2*l))) : alpha*unit;
      const g::Real m=free[4] ? -b : (mu-center)/unit;
      const g::Point start{{l,a,b,d,m}};
      if (g::interior(start)) search.run(y,start,free,std::max(tol,1e-12),cap);
      if (!free[0] && free[3] && !std::isfinite(search.value)) {
        auto short_scale=start;
        short_scale[3]=.35;
        if (g::interior(short_scale)) search.run(y,short_scale,free,std::max(tol,1e-12),cap);
      }
      if (!free[0] || count==1) break;
    }
    const auto reached=[&] { return std::max(search.value,search.witness); };
    if (!constant) {
      // Values per observation in sample units. Before a limit wins, search
      // again from finite points beside it.
      const auto rivals=g::rivals(x,y,center,unit,lambda,alpha,beta,delta,mu);
      const auto level=[&](const g::Rival& v) { return v.law.ll/n+std::log(unit); };
      // Without a finite fit, a search that drifted into the limit may equal it
      // to rounding.
      const auto above=[&](const g::Rival& v) {
        const g::Real slack=1e-12*(1+std::abs(reached()));
        return level(v)>reached()+(std::isfinite(search.value) ? slack : -slack);
      };
      const g::Rival* best=nullptr;
      // A converging search takes a few steps from here. Others drift to a limit.
      const int restart_cap=std::min(cap,40);
      const bool exhausted=search.exhausted;
      for (const auto& v:rivals) {
        if (!above(v)) continue;
        for (auto start:v.starts) {
          if (!free[4]) start[4]=(mu-center)/unit;
          if (g::interior(start)) search.run(y,start,free,std::max(tol,1e-12),restart_cap);
        }
        for (auto probe:v.probes) {
          if (!free[4]) probe[4]=(mu-center)/unit;
          const auto value=g::loglik(y,probe);
          if (std::isfinite(value)) search.witness=std::max(search.witness,value);
        }
      }
      search.exhausted=exhausted;
      for (const auto& v:rivals)
        if (above(v) && (!best || v.law.ll>best->law.ll)) best=&v;
      if (best) {
        r.iterations=search.iterations;
        if (best->law.improvable) return fail(GhStatus::Unresolved,OutcomeReason::Unresolved);
        if (best->law.unresolved_threshold)
          return fail(GhStatus::NumericalFailure,OutcomeReason::Conditioning);
        r.stop_detail=limit_detail(best->law.coef,best->law.ll,best->law.model);
        if (r.stop_detail.candidates.empty()) return r;
        r.status=GhStatus::Limit;
        r.decision=FitOutcome::limit(false);
        return r;
      }
    }
    r.iterations=search.iterations;
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(GhStatus::IterationFailure,OutcomeReason::NoConvergence);
      return fail(GhStatus::Unresolved,OutcomeReason::Unresolved);
    }
    if (search.witness>search.value+1e-12*(1+std::abs(search.value)))
      return fail(GhStatus::Unresolved,OutcomeReason::Unresolved);
    if (free[0]) lambda=search.best[0];
    if (free[1]) alpha=search.best[1]/unit;
    if (free[2]) beta=search.best[2]/unit;
    if (free[3]) delta=unit*search.best[3];
    if (free[4]) mu=center+unit*search.best[4];
    if (!g::valid(lambda,alpha,beta,delta,mu)) return r;
  }
  r.lambda=lambda; r.alpha=alpha; r.beta=beta; r.delta=delta; r.mu=mu;
  g::Real total=0;
  for (double v:x) total+=distributions::dgh(v,lambda,alpha,beta,delta,mu,true);
  r.logLik=total;
  if (!std::isfinite(r.logLik)) return r;
  if (count) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{lambda,alpha,beta,delta,mu},
        {free[0] ? std::max(1.,std::abs(lambda)) : 0,free[1] ? alpha : 0,
         free[2] ? std::max(1.,std::abs(beta)) : 0,free[3] ? delta : 0,free[4] ? delta : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None)
      return fail(GhStatus::NumericalFailure,OutcomeReason::Tolerance);
  }
  r.status=GhStatus::Ok;
  r.decision=count==0 || (count==1 && (free[2] || (free[4] && lambda>=1))) ?
      FitOutcome::singleton(true) : FitOutcome::undetermined();
  return r;
}

} // namespace cppunivariate
