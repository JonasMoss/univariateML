// Poisson-lognormal MLE. For fixed variance the log-intensity mean
// has a strictly decreasing score. Profile in half the variance, which
// has a nonvanishing score on the Poisson boundary.
#pragma once
#include "../../core/libm.hpp"
#include "count_sample.hpp"
#include "dpqr.hpp"

namespace cppunivariate {
enum class PoilogStatus {
  Ok, InvalidArgument, InvalidInput, ZeroLimit, Unattained, IterationFailure, NumericalFailure, Unresolved
};
struct PoilogResult {
  double meanlog=NAN,sdlog=NAN,logLik=NAN;
  int iterations=0;
  bool certified=false;
  StopDetail stop_detail;
  PoilogStatus status=PoilogStatus::NumericalFailure;
};
inline FitOutcome outcome(const PoilogResult& r) {
  switch (r.status) {
    case PoilogStatus::Ok: return r.certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
    case PoilogStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case PoilogStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case PoilogStatus::ZeroLimit: return FitOutcome::limit();
    case PoilogStatus::Unattained: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case PoilogStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case PoilogStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case PoilogStatus::NumericalFailure:
      if (r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)
        return FitOutcome::failure(OutcomeReason::Tolerance);
      if (r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)
        return FitOutcome::failure(OutcomeReason::Conditioning);
      return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return FitOutcome::failure(OutcomeReason::Evaluation);
}

namespace poilog_detail {
struct Point {
  Real m=0,s=0,ll=-INFINITY;
  Real a=0,b=0,aa=0,ab=0,bb=0;
  Real profile(bool held) const {return held ? bb : bb-ab*ab/aa;}
};

// Derivatives in (m,h) where h=s^2/2. The heat equation replaces h
// derivatives by pairs of m derivatives. Integrating by parts lets
// us use the better-conditioned side (normal or Poisson) in each bin.
inline Point evaluate(const mixed_count::Sample& sample,Real m,Real s) {
  const Normal prior{m,s};
  Point point{m,s,0};
  for (const auto& item:sample.frequency) {
    const Real n=item.first,f=item.second;
    Real total=0, a=0,b=0,c=0,d=0;
    const auto add=[&](Real u,Real v,Real w,Real weight) {
      const Real second=u*u-v;
      a+=weight*u;
      b+=weight*second;
      c+=weight*(u*(second-2*v)-w);
      d+=weight*(second*second+2*v*(v-2*u*u)-w*(4*u+1));
      total+=weight;
    };
    if (s==0) {
      const Real rate=std::exp(m);
      add(n-rate,rate,rate,1);
      point.ll+=f*(n*m-rate-libm::lgamma(n+1));
    } else {
      const auto post=prior.posterior(n);
      const bool normal=post.rate.value*s*s>1;
      for (bool left:{true,false}) post.visit(left,[&](Real r,Real weight) {
        if (!(weight>0)) return;
        const Real t=left ? -r : r;
        if (normal) add(((post.peak.dx+t)/s)/s,(1/s)/s,0,weight);
        else {
          const Real rate=post.rate.shifted(t);
          add(n-rate,rate,rate,weight);
        }
      });
      point.ll+=f*(post.peak.log_pois(n)-prior.loss(post.peak.dx)
                +std::log(total/prior.normalizer()));
    }
    a/=total; b/=total; c/=total; d/=total;
    point.a+=f*a; point.b+=f*b;
    point.aa+=f*(b-a*a);
    point.ab+=f*(c-a*b);
    point.bb+=f*(d-b*b);
  }
  return point;
}

struct Search {
  const mixed_count::Sample& sample;
  const Real fixed,tol;
  const int cap;
  PoilogResult& result;
  bool held() const {return !std::isnan(fixed);}
  bool exhausted() const {
    result.status=PoilogStatus::IterationFailure;
    return false;
  }
  bool profile(Real s,Point& p) const {
    if (held() || s==0) {
      p=evaluate(sample,held()?fixed:std::log(sample.mean),s);
      return std::isfinite(p.ll);
    }
    Real m=std::log(sample.mean)-std::min(s*s/2,s),lo=-INFINITY,hi=INFINITY;
    Real width=std::max(Real(1),s);
    for (int i=0;i<cap;++i) {
      ++result.iterations;
      p=evaluate(sample,m,s);
      if (!std::isfinite(p.ll+p.a)) return false;
      if (p.a>0) lo=m; else hi=m;
      const Real scale=std::max(Real(1),std::abs(m));
      const Real step=p.aa<0 ? -p.a/p.aa : Real(INFINITY);
      if (std::abs(step)<=tol*scale/32) {
        // Check signs at an interval within the public tolerance.
        const Real w=tol*scale/4;
        const Point l=evaluate(sample,m-w,s),r=evaluate(sample,m+w,s);
        if (!(l.a>0 && r.a<0)) return false;
        return true;
      }
      Real next=m+step;
      if (!(next>lo && next<hi && std::abs(step)<width))
        next=std::isfinite(lo) && std::isfinite(hi) ? (lo+hi)/2
            : p.a>0 ? m+width : m-width;
      width*=2;
      m=next;
    }
    return exhausted();
  }

  // A downward crossing of the profile score. Test both public
  // coefficients, including movement of the fitted mean along the profile.
  bool refine(Point l,Point r,Point& p) const {
    Real s=(l.s+r.s)/2;
    for (int i=0;i<cap;++i) {
      ++result.iterations;
      if (!profile(s,p)) return false;
      const Real h=p.profile(held());
      const Real ds=h<0 ? -p.b/(s*h) : Real(INFINITY);
      if (std::abs(ds)<=tol*s/16) {
        const Real shift=held()?0:std::abs(p.ab/p.aa*s);
        const Real w=tol*std::min(s,std::max(Real(1),std::abs(p.m))/std::max(shift,Real(1e-30)))/4;
        if (!(w>0 && std::abs(ds)<w)) {
          if (s+ds==s) return false;
        } else {
          Point a,b;
          if (!profile(s-w,a) || !profile(s+w,b)) return false;
          if (a.b>0 && b.b<0 && (held() ||
              std::max(std::abs(a.m-p.m),std::abs(b.m-p.m))<=tol*std::max(Real(1),std::abs(p.m))/2))
            return true;
          return false;
        }
      }
      if (p.b>0) l=p; else r=p;
      const Real next=s+ds;
      s=next>l.s && next<r.s ? next : (l.s+r.s)/2;
    }
    return exhausted();
  }
};
} // namespace poilog_detail

inline PoilogResult poilog_mle(ispan x,double meanlog=NAN,double sdlog=NAN,
                               double tol=1e-10,int maxit=200) {
  namespace p=poilog_detail;
  PoilogResult r;
  const auto fail=[&](PoilogStatus st){r.status=st;return r;};
  const bool fm=std::isnan(meanlog), fs=std::isnan(sdlog);
  if (std::isinf(meanlog) || std::isinf(sdlog) || sdlog<0 ||
      ((fm||fs) && !(tol>0 && std::isfinite(tol) && maxit>0))) return fail(PoilogStatus::InvalidArgument);
  const mixed_count::Sample sample(x);
  if (!sample.valid()) return fail(PoilogStatus::InvalidInput);
  const auto finish=[&](double m,double s,bool certified) {
    if (!poilog_detail::valid(m,s)) return r;
    r.meanlog=m; r.sdlog=s; r.certified=certified;
    ExtendedReal ll=0;
    for (const auto& kv:sample.frequency)
      ll+=kv.second*distributions::dpoilog(kv.first,m,s,true);
    r.logLik=ll;
    if (!std::isfinite(r.logLik)) return r;
    if (fm||fs) {
      if (s!=0) {
        r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
        r.stop_detail.attainable_tol=1e-12;
      }
      record_accuracy(r,tol,{m,s},{fm ? std::max(1.,std::abs(m)):0,fs?s:0});
      if (r.stop_detail.accuracy_stop!=AccuracyStop::None) return r;
    }
    return fail(PoilogStatus::Ok);
  };
  if (!fm && !fs) return finish(meanlog,sdlog,true);
  if (sample.mean==0) {
    if (fm) {
      r.stop_detail=limit_detail({0},0,StopModel::Pois);
      return fail(PoilogStatus::ZeroLimit);
    }
    // For fixed m, pair the Gaussian at +/- z. Its conditional
    // zero mass has no internal maximum as s*z runs from 0 to infinity.
    // Greatest binary64 value below log(log(2)).
    if (meanlog<=-.36651292058166435) return finish(meanlog,0,true);
    return fail(PoilogStatus::Unattained);
  }
  if (fm && ((fs && sample.adjacent()) || sdlog==0))
    return finish(std::log(sample.mean),0,true);
  const p::Search search{sample,meanlog,std::clamp(tol,1e-12,1e-10),
                         static_cast<int>(solver_budget(maxit)),r};
  p::Point left;
  if (!search.profile(fs ? 0 : sdlog,left)) return r;
  if (!fs) return finish(left.m,sdlog,true);
  p::Point best;
  if (left.b<0 || (left.b==0 && left.profile(!fm)<0)) best=left;
  ExtendedReal seen=left.ll;
  ExtendedReal s=std::min(ExtendedReal(.125),1/std::sqrt(sample.mean));
  for (int i=0;i<search.cap;++i) {
    ++r.iterations;
    p::Point right;
    if (!search.profile(s,right)) return r;
    seen=std::max(seen,right.ll);
    if (left.b>0 && right.b<=0) {
      p::Point candidate;
      if (!search.refine(left,right,candidate)) return r;
      if (candidate.ll>best.ll) best=candidate;
    }
    // Every positive count k costs at least log(k*s*sqrt(2*pi))
    // in negative log probability by integration in log intensity.
    const auto zero_bound=fm ? 0 : std::max(-std::exp(meanlog),-std::log(2.));
    const auto upper=-sample.positive*(std::log(s)+mixed_count::half_log_two_pi)
                   -sample.sumlogs+(sample.n-sample.positive)*zero_bound;
    if (upper<seen) {
      if (best.ll<seen-1e-13*(1+std::abs(seen))) return fail(PoilogStatus::Unresolved);
      return finish(best.m,best.s,false);
    }
    left=right;
    s*=2;
    if (!std::isfinite(s)) return r;
  }
  search.exhausted();
  return r;
}
} // namespace cppunivariate
