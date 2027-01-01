// Sichel likelihood in log-GIG coordinates. Each count has another
// log-GIG posterior. Its first two sufficient-statistic moments give
// the score and observed information with no Bessel order differences.
#pragma once
#include "../../core/libm.hpp"
#include "dpqr.hpp"
#include "../poilog/count_sample.hpp"
#include "../gig/mle.hpp"
#include "../nbinom/mle.hpp"

namespace cppunivariate {
enum class SichelStatus {
  Ok, InvalidArgument, InvalidInput, ZeroLimit, PoissonLimit, NbinomLimit,
  InvGammaLimit, Budget, IterationFailure, NumericalFailure, Unresolved
};
struct SichelResult {
  double lambda=NAN,chi=NAN,psi=NAN,logLik=NAN;
  int iterations=0;
  bool certified=false;
  StopDetail stop_detail;
  SichelStatus status=SichelStatus::NumericalFailure;
};
inline FitOutcome outcome(const SichelResult& r) {
  switch (r.status) {
    case SichelStatus::Ok: return r.certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
    case SichelStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case SichelStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case SichelStatus::ZeroLimit: return FitOutcome::limit();
    case SichelStatus::PoissonLimit:
    case SichelStatus::NbinomLimit:
    case SichelStatus::InvGammaLimit: return FitOutcome::limit(r.certified);
    case SichelStatus::Budget: return FitOutcome::budget();
    case SichelStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case SichelStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case SichelStatus::NumericalFailure:
      if (r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)
        return FitOutcome::failure(OutcomeReason::Tolerance);
      if (r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)
        return FitOutcome::failure(OutcomeReason::Conditioning);
      return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return FitOutcome::failure(OutcomeReason::Evaluation);
}

namespace sichel_detail {
typedef gig_detail::Point Point;
typedef gig_detail::Matrix Matrix;
typedef gig_detail::Mask Mask;
typedef gig_detail::Evaluation Evaluation;

struct Moments {
  Real integral=0;
  Point mean{};
  Matrix covariance{};
  Moments(const gig_detail::Kernel& k,Real shift,Real a,Real b) {
    for (bool left:{true,false}) {
      auto accumulate=[&](Real d,Real weight) {
        if (!(weight>0)) return;
        const Real t=shift+(left ? -d : d);
        const Point z{{t,-a*std::expm1(-t),b==0 ? 0 : -b*std::expm1(t)}};
        integral+=weight;
        for (int j=0;j<3;++j) {
          const Real first=weight*z[j];
          mean[j]+=first;
          for (int h=0;h<=j;++h) covariance[j][h]+=first*z[h];
        }
      };
      k.side(left).visit(accumulate,2);
    }
    for (int j=0;j<3;++j) {
      mean[j]/=integral;
      for (int h=0;h<=j;++h)
        covariance[j][h]=covariance[j][h]/integral-mean[j]*mean[h];
    }
  }
  // On the inverse-gamma boundary chi/(2W) is Gamma(-lambda,1).
  explicit Moments(Real shape) {
    integral=std::exp(libm::lgamma(shape)+shape*(1-std::log(shape)));
    mean[0]=std::log(shape)-special::digamma(shape);
    covariance[0][0]=special::trigamma(shape);
    covariance[1][0]=1;
    covariance[1][1]=shape;
  }
};

inline Evaluation evaluate(const mixed_count::Sample& sample,const Point& point) {
  Evaluation e;
  if (!(point[1]>0 && point[2]>=0 && std::isfinite(point[0]) &&
        std::isfinite(point[1]) && std::isfinite(point[2]))) return e;
  if (point[2]==0 && !(point[0]<0)) return e;
  const Prior prior(point[0],point[1],point[2]);
  const Real a=std::exp(prior.kernel.log_q), b=std::exp(prior.kernel.log_p);
  const Moments model=point[2]==0 ? Moments(-point[0]) : Moments(prior.kernel,0,a,b);
  e.value=0;
  for (const auto& item:sample.frequency) {
    const Real n=item.first,f=item.second/sample.n;
    const auto post=prior.posterior(n);
    const Moments m(post.kernel,post.peak.dx,a,b);
    e.value+=f*(post.peak.log_pois(n)-prior.loss(post.peak.dx)
                 +std::log(m.integral/model.integral));
    for (int j=0;j<3;++j) {
      e.score[j]+=f*(m.mean[j]-model.mean[j]);
      for (int h=0;h<=j;++h)
        e.information[j][h]+=f*(model.covariance[j][h]-m.covariance[j][h]);
    }
  }
  // Chain rule for log chi and log psi.
  for (int j=1;j<3;++j) e.information[j][j]-=e.score[j];
  return e;
}

struct Search {
  const mixed_count::Sample& sample;
  Real tol;
  int cap;
  SichelResult& out;
  Point best{};
  Real interior=-INFINITY,seen=-INFINITY,bound=0;
  Real face=-INFINITY;
  SichelStatus which=SichelStatus::Unresolved;
  StopDetail evidence{};
  bool exhausted=false;

  void limit(SichelStatus st,StopModel model,std::vector<double> coef,Real ll) {
    if (std::isfinite(ll) && ll>face && valid_stop_coefficients(model,coef)) {
      face=ll;
      which=st;
      evidence=limit_detail(coef,ll*sample.n,model);
    }
  }
  void poisson() {
    Real ll=0;
    for (const auto& item:sample.frequency)
      ll+=item.second*distributions::dpois(item.first,sample.mean,true);
    limit(SichelStatus::PoissonLimit,StopModel::Pois,{double(sample.mean)},ll/sample.n);
  }

  // Propagate a local score roundoff allowance through the inverse
  // information. A flat index profile can make this the limiting check.
  Real noise(const Evaluation& at,const Point& x,const Mask& free) const {
    Point err{};
    for (int j=0;j<3;++j) if (free[j]) {
      Evaluation f=at;
      f.score={};
      f.score[j]=16*std::numeric_limits<Real>::epsilon()*(1+std::sqrt(at.information[j][j]));
      Point z{};
      if (!gig_detail::direction(f,free,z)) return INFINITY;
      for (int h=0;h<3;++h) err[h]+=std::abs(z[h]);
    }
    return std::max({err[0]/std::max(Real(1),std::abs(x[0])),err[1],err[2]});
  }

  void solve(Point x,const Mask& free) {
    const bool inv=x[2]==0;
    auto at=evaluate(sample,x);
    const Real eps=std::numeric_limits<double>::epsilon();
    bool small=false;
    for (int i=0; i<=cap; ++i) {
      if (!std::isfinite(at.value)) return;
      seen=std::max(seen,at.value);
      Point step{};
      const bool regular=gig_detail::direction(at,free,step);
      if (!regular) {
        // Diagonal trust-region regularization is used for ascent
        // only. A claimed maximum must pass an unregularized solve.
        Real ridge=1e-5;
        bool ok=false;
        for (int j=0;j<cap && std::isfinite(ridge);++j,ridge*=10) {
          auto f=at;
          for (int h=0;h<3;++h)
            f.information[h][h]+=ridge*(1+std::abs(at.information[h][h]));
          step={};
          if (gig_detail::direction(f,free,step)) {ok=true; break;}
        }
        if (!ok) {exhausted=true;return;}
      }
      const Real unit=std::max(Real(1),std::abs(x[0]));
      const Real delta=std::max({std::abs(step[0])/unit,std::abs(step[1]),std::abs(step[2])});
      const bool accurate=regular && delta<std::min(Real(1e-10),tol)/16;
      if (accurate && small) {
        if (inv) {
          if (x[0]<-1)
            limit(SichelStatus::InvGammaLimit,StopModel::PoissonInvGamma,
                  {double(-x[0]),double(x[1]/2)},at.value);
        } else if (at.value>interior) {
          best=x;
          interior=at.value;
          bound=noise(at,x,free);
        }
        return;
      }
      if (i==cap) {exhausted=true; return;}
      ++out.iterations;
      Real alpha=delta>1 ? 1/delta : 1;
      if (inv && step[0]>0) alpha=std::min(alpha,-x[0]/(2*step[0]));
      Real gain=0;
      for (int j=0;j<3;++j) gain+=step[j]*at.score[j];
      small=accurate;
      bool accepted=false;
      for (int j=0;j<cap && alpha>0;++j,alpha/=2) {
        const Point y{{x[0]+alpha*step[0],x[1]*std::exp(alpha*step[1]),x[2]*std::exp(alpha*step[2])}};
        if (!(y[1]>0 && (inv || y[2]>0))) return;
        auto next=evaluate(sample,y);
        if (std::isfinite(next.value) &&
            next.value>=at.value+alpha*gain/1024-16*eps*(1+std::abs(at.value))) {
          if (!regular && next.value<=at.value && alpha*gain<eps) return;
          // A decaying log-coordinate score at an open face cannot
          // establish an interior fit. The face itself is fit separately.
          if (!accurate && next.value<=face && delta>1e-4) {
            const Real gap=face-next.value;
            if (gap<1e-10 && next.value-at.value<1e-11) return;
            // On a concentrated path, do not chase vanishing gains
            // below the attainable Poisson comparison. This is a
            // numerical stop, never a proof of global optimality.
            const Real concentration=std::hypot(y[0],std::sqrt(y[1])*std::sqrt(y[2]));
            if (which==SichelStatus::PoissonLimit && sample.variance<=sample.mean &&
                concentration>1000 && gap<.001) return;
          }
          at=next; x=y; accepted=true; break;
        }
      }
      if (!accepted) {exhausted=true;return;}
    }
  }
};

// Set the mode of log W to the log sample mean whenever the holds
// permit it. h supplies a moment scale for the log-mode curvature.
inline Point initial(Real mean,Real h,Point x,const Mask& free) {
  if (free[1] && free[2]) {
    const Real t=h/2;
    x[1]=2*mean*(t+std::max(Real(0),-x[0]));
    x[2]=2/mean*(t+std::max(Real(0),x[0]));
  } else {
    if (free[1]) x[1]=2*mean*(free[0] ? h/2 : std::max(h/16,mean*x[2]/2-x[0]));
    if (free[2]) x[2]=2/mean*(free[0] ? h/2 : std::max(h/16,x[1]/(2*mean)+x[0]));
    if (free[0]) x[0]=mean*x[2]/2-x[1]/(2*mean);
  }
  return x;
}
} // namespace sichel_detail

inline SichelResult sichel_mle(ispan x,double lambda=NAN,double chi=NAN,double psi=NAN,
                               double tol=1e-10,int maxit=200) {
  namespace s=sichel_detail;
  SichelResult r;
  const auto fail=[&](SichelStatus st){r.status=st;return r;};
  const s::Mask free{{std::isnan(lambda),std::isnan(chi),std::isnan(psi)}};
  const int nfree=std::count(free.begin(),free.end(),true);
  if (std::isinf(lambda) || std::isinf(chi) || std::isinf(psi) || chi<=0 || psi<=0 ||
      (nfree && !(tol>0 && std::isfinite(tol) && maxit>0))) return fail(SichelStatus::InvalidArgument);
  const mixed_count::Sample sample(x);
  if (!sample.valid()) return fail(SichelStatus::InvalidInput);
  const int cap=static_cast<int>(solver_budget(maxit));
  s::Search search{sample,std::max(tol,1e-12),cap,r};
  if (nfree==0) search.best={{lambda,chi,psi}};
  else if (sample.mean==0) {
    if (free[0] || free[2] || lambda<=0) {
      r.stop_detail=limit_detail({0},0,StopModel::Pois);
      r.certified=true;
      return fail(SichelStatus::ZeroLimit);
    }
    const double prob=psi/(psi+2);
    if (!(prob>0 && prob<1)) return r;
    r.stop_detail=limit_detail({lambda,prob},sample.n*lambda*std::log(prob),StopModel::Nbinom);
    r.certified=true;
    return fail(SichelStatus::NbinomLimit);
  } else {
    if (nfree>=2) {
      search.poisson();
      if (sample.adjacent()) {
        r.stop_detail=search.evidence;
        r.certified=true;
        return fail(SichelStatus::PoissonLimit);
      }
    }
    if (free[1] && (free[0] || lambda>0)) {
      const auto nb=nbinom_mle(x,1e-10,cap,lambda,free[2] ? NAN : psi/(psi+2));
      if (nb.status==NbinomStatus::Ok && nb.size>0 && nb.prob>0 && nb.prob<1)
        search.limit(SichelStatus::NbinomLimit,StopModel::Nbinom,{nb.size,nb.prob},nb.logLik/sample.n);
      else if (nb.status!=NbinomStatus::Underdispersed) {
        if (nb.certificate_failure!=NbinomCertificateFailure::Budget) return r;
        r.stop_detail=nb.stop_detail;
        r.stop_detail.budget_exhausted=true;
        return fail(SichelStatus::Budget);
      }
    }
    const auto m=sample.mean;
    const auto h=sample.variance>m ? std::clamp(m*m/(sample.variance-m),s::Real(.1),s::Real(32)) : s::Real(4);
    if (free[2] && (free[0] || lambda < -1)) {
      // For shape <= 1 the infinite prior mean gives a strictly
      // positive inward psi score, ruling out this boundary.
      const s::Real shape=free[0] ? h+2 : -lambda;
      const s::Point start{{-shape,free[1] ? 2*m*(shape-1) : chi,0}};
      search.solve(start,{{free[0],free[1],false}});
    }
    if (nfree==3) {
      // The gamma and inverse-gamma moment scales and the inverse
      // Gaussian slice supply distinct concentration regimes.
      search.solve({{-.5,m*h,h/m}},free);
      search.solve({{h,m*h/8,2*h/m}},free);
      search.solve({{-h-2,2*m*(h+1),h/(8*m)}},free);
    } else {
      const s::Point input{{lambda,chi,psi}};
      search.solve(s::initial(m,h,input,free),free);
      if (nfree>=2) search.solve(s::initial(m,h/8,input,free),free);
    }
    if (search.exhausted) return fail(SichelStatus::IterationFailure);
    const auto winner=std::max(search.interior,search.face);
    const s::Real margin=1e-12*(1+std::abs(search.seen));
    if (!std::isfinite(winner) || !std::isfinite(search.seen) || winner<search.seen-margin ||
        (std::isfinite(search.interior) && std::abs(search.interior-search.face)<margin)) {
      return fail(SichelStatus::Unresolved);
    }
    if (search.face>search.interior) {
      if (search.which==SichelStatus::PoissonLimit && sample.variance>sample.mean)
        return fail(SichelStatus::Unresolved);
      r.stop_detail=search.evidence;
      return fail(search.which);
    }
  }
  r.lambda=search.best[0]; r.chi=search.best[1]; r.psi=search.best[2];
  if (!gig_detail::valid(r.lambda,r.chi,r.psi)) return r;
  s::Real ll=0;
  for (const auto& kv:sample.frequency)
    ll+=kv.second*distributions::dsichel(kv.first,r.lambda,r.chi,r.psi,true);
  r.logLik=ll;
  if (!std::isfinite(r.logLik)) return r;
  if (nfree) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    if (!std::isfinite(search.bound)) return r;
    record_accuracy(r,tol,{r.lambda,r.chi,r.psi},
      {free[0] ? std::max(1.,std::abs(r.lambda)):0,free[1]?r.chi:0,free[2]?r.psi:0},search.bound);
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None) return r;
  }
  r.certified=nfree==0;
  return fail(SichelStatus::Ok);
}
} // namespace cppunivariate
