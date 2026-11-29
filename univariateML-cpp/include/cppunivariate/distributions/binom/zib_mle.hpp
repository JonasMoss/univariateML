#pragma once
#include "../../core/outcome.hpp"
#include "zib_face_certificate.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/discrete_stop.hpp"
#include "ztbinom_mle.hpp"
#include "../pois/zip_mle.hpp"
#include "../binom/mle.hpp"
namespace cppunivariate {
enum class ZibStatus { Ok, InvalidInput, InvalidSize, ZipLimit, IterationFailure, FaceTie };
struct ZibResult {double size, prob, pi, logLik;int iterations;ZibStatus status;  StopDetail stop_detail{};
  bool certified = true;
  bool accuracy_failure = false;

  bool unique = true;
  bool evaluation_failure = false;
  bool singleton_proved=false;
  MaximizerSet maximizers{};
};
namespace zib_fit_detail {
inline MaximizerSet binomial_maximizers(MaximizerSet set, double pi) {
  if (!set.size) return set;
  set.dimension = 3;
  for (std::size_t i = 0; i < set.size; ++i) {
    auto& piece = set.pieces[i].value;
    if (std::holds_alternative<Points>(piece)) {
      auto& points = std::get<Points>(piece);
      for (std::size_t j = 0; j < points.size; ++j) {
        auto& point = points.values[j];
        point.estimate.values[2] = pi;
        if (point.enclosure)
          point.enclosure->lower.values[2] = point.enclosure->upper.values[2] = pi;
      }
    } else {
      std::get<Box>(piece).axes[2] = fixed(pi);
    }
  }
  return set;
}

inline ZibResult zib_mle_proposal(ispan x,double tol=1e-10,int maxit=200,
    double fixed_size=std::numeric_limits<double>::quiet_NaN(),
    double fixed_prob=std::numeric_limits<double>::quiet_NaN(),double fixed_pi=std::numeric_limits<double>::quiet_NaN()) {
  maxit = static_cast<int>(solver_budget(maxit));
  auto stopped = [&]() -> ZibResult {
  const bool fixed=!std::isnan(fixed_size);
  if(fixed && (!(fixed_size>=0)||!std::isfinite(fixed_size)||fixed_size!=std::floor(fixed_size)))
    return {0,0,0,0,0,ZibStatus::InvalidSize};
  if(x.size()==0||!(tol>0)||!std::isfinite(tol)||maxit<1)return {0,0,0,0,0,ZibStatus::InvalidInput};
  double sum=0,zeros=0;int mx=0;
  for(int v:x) {if(v<0)return {0,0,0,0,0,ZibStatus::InvalidInput};sum+=v;zeros+=v==0;mx=std::max(mx,v);}
  if(fixed && fixed_size<mx)return {0,0,0,0,0,ZibStatus::InvalidSize};
  if(sum==0 && std::isnan(fixed_prob) && std::isnan(fixed_pi))return {fixed?fixed_size:1,0,0,0,0,ZibStatus::Ok};
  const double n=x.size(), z=zeros/n, m=sum/n, pm=sum==0?0:sum/(n-zeros);
  const bool fp=!std::isnan(fixed_prob),fi=!std::isnan(fixed_pi);
  if((fp && (!std::isfinite(fixed_prob)||fixed_prob<0||fixed_prob>1)) ||
     (fi && (!std::isfinite(fixed_pi)||fixed_pi<0||fixed_pi>1)))return {0,0,0,0,0,ZibStatus::InvalidInput};
  if(fi && fixed_pi==1 && sum>0)return {0,0,0,0,0,ZibStatus::InvalidInput};
  if(fp || fi) {
    const auto evaluate=[&](double r,double p) {
      const double logf0=(r==0 || p==0)?0:(p==1?-INFINITY:r*std::log1p(-p));
      const double f0=std::exp(logf0);
      const double inflation=fi?fixed_pi:(sum==0 && logf0<0?1:(f0<z?(z-f0)/(1-f0):0));
      const double zero_lo=special::log_sum_exp(std::log(inflation),std::log1p(-inflation)+logf0);
      const double zero_up=std::log1p(-inflation)+special::log1mexp(logf0);
      const double zero_log=zero_lo<zero_up?zero_lo:special::log1mexp(zero_up);
      double ll=0;
      for(int v:x) {
        if(v==0)ll+=zero_log;
        else ll+=std::log1p(-inflation)+zero_detail::bin_logpmf(v,r,p);
      }
      const auto status=std::isfinite(ll)?ZibStatus::Ok:
        (p>0 && p<1 && inflation<1?ZibStatus::IterationFailure:ZibStatus::InvalidInput);
      ZibResult out{r,p,inflation,ll,0,status};
      if(status==ZibStatus::IterationFailure) {out.evaluation_failure=true;out.stop_detail.loglik_upper=INFINITY;}
      return out;
    };
    const auto held_profile=[&](double r) {
      if(fp)return evaluate(r,fixed_prob);
      if(sum==0)return evaluate(r,0);
      if(fixed_pi==0 || zeros==0)return evaluate(r,m/r);
      if(fixed_pi==1)return evaluate(r,.5);
      // At any stationary point m/r <= p <= positive_mean/r.
      // Turning points of (1-p)^r*(n*r*p-S)/(S-k*r*p)
      // are the roots of a quadratic. Partition there to isolate every root.
      const double k=n-zeros, lower=m/r, upper=std::min(1.,sum/(k*r));
      std::vector<double> points{lower,upper};
      // Use u=r*p: recovering p coefficients by differencing values at
      // 0, 1/2, 1 loses the linear coefficient for a large held size.
      const double a=n*k,b=-sum*(n+k)-sum*zeros/r,c=sum*sum+sum*zeros;
      double disc=b*b-4*a*c;
      const double arithmetic=4096*std::numeric_limits<double>::epsilon()*(1+b*b+4*a*c);
      if(!std::isfinite(disc)) {
        auto out=evaluate(r,lower);out.status=ZibStatus::IterationFailure;return out;
      }
      bool uncertain_turns=std::abs(disc)<=arithmetic;
      const bool near_turns=uncertain_turns;
      if(uncertain_turns) {
        // Multiplication by integer size squared clears all denominators.
        // Positive integer intermediates below this mantissa bound are exact.
        const CPPUNIV_EXTENDED_REAL R=r,S=sum,K=k,Z=zeros,H=n;
        const CPPUNIV_EXTENDED_REAL t=(H+K)*R+Z;
        const CPPUNIV_EXTENDED_REAL left=S*S*t*t,right=4*H*K*(S*S+S*Z)*R*R;
        if(std::isfinite(left+right) && left+right<std::ldexp(static_cast<CPPUNIV_EXTENDED_REAL>(1),
            std::numeric_limits<CPPUNIV_EXTENDED_REAL>::digits-2)) {
          disc=static_cast<double>((left-right)/(R*R));uncertain_turns=false;
        }
      }
      if(uncertain_turns) {
        const double vertex=-b/(2*a*r);
        if(vertex>lower && vertex<upper)points.push_back(vertex);
      }
      if(disc>0) {
        const double q=-.5*(b+std::copysign(std::sqrt(disc),b));
        for(double u : {q/a,c/q}) {
          const double p=u/r;
          if(p>lower && p<upper)points.push_back(p);
        }
      }
      std::sort(points.begin(),points.end());
      // The necessary score interval has interior endpoints, not extra
      // maximizers. Only the physical endpoint p=1 competes without a root.
      auto best=evaluate(r,upper);
      bool candidate_seen=upper==1 && best.status==ZibStatus::Ok;
      double runner=-INFINITY;
      const auto consider=[&](double p) {
        const auto candidate=evaluate(r,p);
        if(candidate.status!=ZibStatus::Ok){best.status=ZibStatus::IterationFailure;return false;}
        if(candidate_seen && p!=best.prob)runner=std::max(runner,candidate.logLik>best.logLik?best.logLik:candidate.logLik);
        if(!candidate_seen || candidate.logLik>best.logLik)best=candidate;
        candidate_seen=true;return true;
      };
      const double logpi=std::log(fixed_pi),logremaining=std::log1p(-fixed_pi);
      const auto score=[&](double p) {
        const double logq=logremaining+r*std::log1p(-p),scale=std::max(logpi,logq),u=r*p;
        return std::exp(logpi-scale)*(sum-k*u)+std::exp(logq-scale)*(sum-n*u);
      };
      for(std::size_t j=1;j<points.size();++j) {
        double lo=points[j-1],hi=points[j];
        const double sl=score(lo),sh=score(hi);
        if(!std::isfinite(sl) || !std::isfinite(sh)){best.status=ZibStatus::IterationFailure;return best;}
        if(sl==0 || sh==0) {
          if(sl==0 && !consider(lo))return best;
          if(sh==0 && !consider(hi))return best;
          continue;
        }
        if((sl>0 && sh>0) || (sl<0 && sh<0))continue;
        const bool positive=sl>0;
        for(int it=0;it<maxit;++it) {
          const double mid=lo+(hi-lo)/2;
          const double sm=score(mid);
          if(!std::isfinite(sm)){best.status=ZibStatus::IterationFailure;return best;}
          if((sm>0)==positive)lo=mid;else hi=mid;
        }
        if(hi-lo>tol*std::abs(lo)) {
          best.status=ZibStatus::IterationFailure;return best;
        }
        if(!consider(lo+(hi-lo)/2))return best;
      }
      if(!candidate_seen)best.status=ZibStatus::IterationFailure;
      // Bracketed stationary candidates survive an unresolved turning-point
      // comparison; the numerical search makes no all-branches claim here.
      if(uncertain_turns)best.certified=false;
      if(near_turns && best.status==ZibStatus::Ok) {
        // Exact turning-point arithmetic alone does not enclose a nearly
        // multiple probability root. Require padded signs at a tol-sized band.
        if(best.prob>0 && best.prob<1) {
          const double radius=.25*std::min(tol,1.)*best.prob;
          const double left=std::max(lower,best.prob-radius),right=std::min(upper,best.prob+radius);
          const double pad=256*std::numeric_limits<double>::epsilon()*(1+sum+n*(r*best.prob));
          if(!(score(left)>pad && score(right)<-pad))best.certified=false;
        }
        const double margin=1e-9*n+4096*std::numeric_limits<double>::epsilon()*(1+std::abs(best.logLik));
        if(runner+margin>=best.logLik)best.certified=false;
      }
      return best;
    };
    if(fixed)return held_profile(fixed_size);
    // Size zero makes the zero mass one for every valid held subset.
    // In particular, size one is suboptimal when p>0 and pi<1 are held.
    if(sum==0)return held_profile(0);
    if(fp) {
      if(fixed_prob==0 || fixed_prob==1)return held_profile(mx);
      const std::int64_t cap=enumeration_budget(maxit);
      std::int64_t cost=static_cast<std::int64_t>(x.size());for(int v:x){if(cost>cap || v>cap-cost){cost=cap+1;break;}cost+=v;}
      if(cost>cap){ZibResult failed{NAN,fixed_prob,fi?fixed_pi:NAN,NAN,0,ZibStatus::IterationFailure};failed.stop_detail=discrete_budget(failed.stop_detail);return failed;}
      auto best=held_profile(mx);
      std::int64_t work=cost;
      for(std::int64_t j=1;;++j) {
        if(cost>cap-work){
          best.status=ZibStatus::IterationFailure;
          best.stop_detail=discrete_budget(best.stop_detail);
          best.stop_detail.candidates.push_back({{best.size,best.prob,best.pi},best.logLik,best.logLik});
          best.stop_detail.loglik_lower=best.logLik;
          if(std::isfinite(best.logLik)){best.status=ZibStatus::Ok;best.certified=false;}
          return best;
        }
        work+=cost;
        const double r=double(mx)+j;
        auto candidate=held_profile(r);if(candidate.logLik>best.logLik)best=candidate;
        // Each positive mass is bounded by the mass at mx beyond mx/p.
        if(r>=mx/fixed_prob && (n-zeros)*zero_detail::bin_logpmf(mx,r,fixed_prob)<best.logLik)return best;
      }
      best.status=ZibStatus::IterationFailure;return best;
    }
    auto best=held_profile(mx);
    // Exponential grid + golden-section refinement, exactly as
    // ztbinom's free-size search; not a certified unimodality result
    // (see that file's comment and notes/evaluations/2026-10-29-tail85-report.md).
    // The grid always covers the old depth (t<24) -- a strict superset,
    // no existing case regresses -- then keeps growing, governed only
    // by the iteration budget `maxit` and `patience` stable cells, not
    // a hardcoded magnitude.
    int since_improvement=0, t=0;
    const int grid_floor=24, patience=10, cap=static_cast<int>(solver_budget(maxit));
    for(; t<=cap; ++t) {
      bool improved=false;
      auto candidate=held_profile(std::floor(mx+std::exp(t)));
      if(candidate.logLik>best.logLik) {best=candidate;improved=true;}
      bool done=false;
      const double opt=ztbinom_detail::maximize([&](double u){return held_profile(mx+std::exp(u)).logLik;},t-1,t+1,tol,maxit,done);
      if(!done) {best.status=ZibStatus::IterationFailure;return best;}
      for(double r:{std::floor(mx+std::exp(opt)),std::ceil(mx+std::exp(opt))}) {
        candidate=held_profile(r);if(candidate.logLik>best.logLik) {best=candidate;improved=true;}
      }
      if(improved) since_improvement=0; else ++since_improvement;
      if(t>=grid_floor && since_improvement>patience) break;
    }
    // J1 isolates all held-inflation ZIP branches, including ambiguity.
    const auto face=zip_mle(x,NAN,fixed_pi,maxit);
    if(face.status==ZipStatus::Ok && face.logLik>=best.logLik-1e-8*n) {
      best.status=ZibStatus::ZipLimit;
      best.stop_detail=discrete_face(StopModel::Zip,{face.lambda,fixed_pi},face.logLik);
    }
    if(face.status==ZipStatus::Tie &&
       (!std::isfinite(face.stop_detail.loglik_upper) || face.stop_detail.loglik_upper>=best.logLik-1e-8*n)) {
      // Keep all certified ZIP rate intervals. A positive signed tail and
      // finite-prefix exclusion can prove escape without choosing one mode.
      auto detail=face.stop_detail;double value=-INFINITY;
      for(auto& candidate:detail.candidates) {
        candidate.model=StopModel::Zip;
        const auto point=zip_mle(x,candidate.coef[0],fixed_pi,maxit);
        if(point.status==ZipStatus::Ok && point.logLik>value) {
          value=point.logLik;detail.limit_coef=candidate.coef;
        }
      }
      detail.limit_model=StopModel::Zip;detail.limit_loglik=value;
      detail.loglik_lower=std::max(detail.loglik_lower,value);
      best.status=std::isfinite(value) && std::isfinite(detail.loglik_upper)?ZibStatus::FaceTie:ZibStatus::IterationFailure;
      best.stop_detail=detail;
    }
    // Ran out of the iteration budget while still improving, rather
    // than stabilizing: the budget, not a size, is exhausted.
    if(best.status==ZibStatus::Ok && t>cap && since_improvement<=patience)best.status=ZibStatus::IterationFailure;
    return best;
  }
  auto profile=[&](double r) {
    double p=zeros==0?m/r:zero_detail::bin_prob(r,pm,maxit);
    // Certify the positive-mean solve before using it to select the constrained
    // inflation branch; an inaccurate root can otherwise select the wrong side.
    const bool root_done=zeros==0 || pm==1 || (p>0 && p<=1 &&
      std::abs((n-zeros)*(r*p/(-std::expm1(r*std::log1p(-p)))-pm))<1e-7);
    // If the unconstrained mixture needs negative inflation, pi=0.
    if(std::exp(r*std::log1p(-p))>z)p=m/r;
    const double logf0=r*std::log1p(-p), f0=std::exp(logf0);
    const double pi=f0<z ? (z-f0)/(-std::expm1(logf0)) : 0;
    double ll=0;
    for(int v:x) {
      if(v==0)ll+=std::log(pi+(1-pi)*f0);
      else ll+=std::log1p(-pi)+zero_detail::bin_logpmf(v,r,p);
    }
    return ZibResult{r,p,pi,ll,0,std::isfinite(ll)&&root_done?ZibStatus::Ok:ZibStatus::IterationFailure};
  };
  if(fixed)return profile(fixed_size);
  auto best=profile(mx);
  // Same exponential-grid search, same caveats as the two loops above:
  // not certified, grid depth extended via the iteration budget and
  // stabilization rather than a hardcoded magnitude.
  int since_improvement=0, t=0;
  const int grid_floor=24, patience=10, cap=static_cast<int>(solver_budget(maxit));
  for(; t<=cap; ++t) {
    bool improved=false;
    const double r=mx+std::exp(t),ll=profile(r).logLik;
    auto candidate=profile(std::floor(r));
    if(candidate.logLik>best.logLik) {best=candidate;improved=true;}
    if(!(ll<profile(mx+std::exp(t-1)).logLik||ll<profile(mx+std::exp(t+1)).logLik)) {
      bool done=false;
      const double opt=ztbinom_detail::maximize([&](double s){return profile(mx+std::exp(s)).logLik;},t-1,t+1,tol,maxit,done);
      if(!done) {best.status=ZibStatus::IterationFailure;return best;}
      const double s=mx+std::exp(opt);
      for(double k:{std::floor(s),std::ceil(s)}) {candidate=profile(k);if(candidate.logLik>best.logLik) {best=candidate;improved=true;}}
    }
    if(improved) since_improvement=0; else ++since_improvement;
    if(t>=grid_floor && since_improvement>patience) break;
  }
  const auto zip=zip_mle(x);
  if(zip.status==ZipStatus::Ok && zip.logLik>=best.logLik-1e-8*n) {best.status=ZibStatus::ZipLimit;
    best.stop_detail=discrete_face(StopModel::Zip,{zip.lambda,zip.pi},zip.logLik);}
  if(best.status==ZibStatus::Ok && t>cap && since_improvement<=patience)best.status=ZibStatus::IterationFailure;
  return best;

  }();

  return stopped;
}
} // namespace zib_fit_detail
inline ZibResult zib_mle_search(ispan x,double tol=1e-10,int maxit=200,
    double fixed_size=NAN,double fixed_prob=NAN, double fixed_pi=NAN) {
  const auto checked_precision=[&](ZibResult out) {
    // Closed binomial reductions and inflation ratios still round to double.
    // Degenerate zero laws have no floating coefficient accuracy to resolve.
    if(out.status==ZibStatus::Ok && out.size>0 && out.prob>0 && out.pi<1 &&
       tol<8*std::numeric_limits<double>::epsilon() &&
       ((std::isnan(fixed_prob) && out.prob<1) || (std::isnan(fixed_pi) && out.pi>0)))
      out.certified=false;
    if(out.status==ZibStatus::Ok && !out.certified) {
      const double searched_prob=out.prob,searched_pi=out.pi,searched_ll=out.logLik;
      double S=0,zeros=0;for(int v:x){S+=v;zeros+=v==0;}
      const double n=x.size(),k=n-zeros;
      bool resolved=true;
      binomial_accuracy::Pair centre(out.prob);double probability_error=0;
      const bool precise=tol<128*std::numeric_limits<double>::epsilon();
      const bool bernoulli_curve=precise && out.size==1 && std::isnan(fixed_pi) && std::isnan(fixed_prob) && S>0 && S<n;
      if(bernoulli_curve) {
        const auto mean=binomial_accuracy::divide(binomial_accuracy::Pair(S),binomial_accuracy::Pair(n));
        out.prob=mean.hi+mean.lo;
        const auto remainder=binomial_accuracy::add(mean,binomial_accuracy::Pair(-out.prob));
        if(remainder.hi>0||(remainder.hi==0&&remainder.lo>0))out.prob=std::nextafter(out.prob,1.);
        centre=binomial_accuracy::Pair(out.prob);
      }
      if(precise && out.size>1 && std::isnan(fixed_pi) && std::isnan(fixed_prob) && zeros>0 && k>0) {
        const auto mean=binomial_accuracy::divide(binomial_accuracy::Pair(S),
          binomial_accuracy::mul(binomial_accuracy::Pair(n),binomial_accuracy::Pair(out.size)));
        const auto mass=binomial_accuracy::truncation_mass(mean,out.size);
        const auto difference=binomial_accuracy::add(binomial_accuracy::mul(binomial_accuracy::Pair(n),
          binomial_accuracy::add(binomial_accuracy::Pair(1),binomial_accuracy::neg(mass))),binomial_accuracy::Pair(-zeros));
        const double eps=std::numeric_limits<double>::epsilon();
        const double pad=128*(out.size+1)*eps*eps*(1+n+zeros);
        if(difference.hi+difference.lo>pad)out.pi=0;
        else out.pi=std::max(out.pi,std::numeric_limits<double>::min());
      }
      if(!bernoulli_curve && std::isnan(fixed_prob) && out.prob>0 && out.prob<1) {
        if(out.size==1 && std::isfinite(fixed_pi)) {
          const auto point=binomial_accuracy::divide(binomial_accuracy::Pair(S),
            binomial_accuracy::mul(binomial_accuracy::Pair(n),binomial_accuracy::add(binomial_accuracy::Pair(1),binomial_accuracy::Pair(-fixed_pi))));
          out.prob=std::min(1.,point.hi+point.lo);
          resolved=out.prob==1 || binomial_accuracy::magnitude(binomial_accuracy::add(point,binomial_accuracy::Pair(-out.prob)))<=tol;
        } else if(std::isfinite(fixed_pi) && fixed_pi>0 && fixed_pi<1 && zeros>0)
          resolved=binomial_accuracy::held_probability(out.prob,out.size,fixed_pi,S,n,k,tol,maxit);
        else if(std::isnan(fixed_pi) && out.pi>0) {
          if(precise) {
            const auto root=binomial_accuracy::precise_positive_root(out.prob,out.size,S,k,tol,maxit);
            resolved=root.ok;
            if(resolved) {
              centre=root.point;probability_error=root.relative_error;
              out.prob=centre.hi+centre.lo;
            }
          } else resolved=binomial_accuracy::positive_probability(out.prob,out.size,S,k,tol,maxit);
        }
        else {
          out.prob=S/(n*out.size);
          resolved=binomial_accuracy::ratio_accuracy(S,n*out.size,out.prob,tol);
        }
      }
      if(std::isnan(fixed_pi) && out.prob>0 && out.pi<1) {
        const ExtendedReal logf=out.size*std::log1p(-static_cast<ExtendedReal>(out.prob));
        const ExtendedReal mass=-std::expm1(logf);
        out.pi=static_cast<double>(std::max(ExtendedReal(0),1-(static_cast<ExtendedReal>(k)/n)/mass));
      }
      if(precise && resolved && std::isnan(fixed_pi) && ((out.pi>0 && out.pi<1)||bernoulli_curve)) {
        if(!std::isnan(fixed_prob))centre=binomial_accuracy::Pair(out.prob);
        resolved=binomial_accuracy::precise_inflation(out.pi,centre,out.size,n,k,probability_error,tol);
      }
      if(precise && resolved && std::isnan(fixed_pi) && std::isnan(fixed_prob) && out.pi>0)
        resolved=binomial_accuracy::magnitude(binomial_accuracy::add(centre,binomial_accuracy::Pair(-out.prob)))+
          probability_error*std::abs(centre.hi)<=tol;
      if(std::isnan(fixed_pi) && std::isnan(fixed_prob) && out.pi==0) {
        const auto mean=binomial_accuracy::divide(binomial_accuracy::Pair(S),
          binomial_accuracy::mul(binomial_accuracy::Pair(n),binomial_accuracy::Pair(out.size)));
        out.prob=mean.hi+mean.lo;
        if(precise)resolved=resolved && binomial_accuracy::magnitude(binomial_accuracy::add(mean,binomial_accuracy::Pair(-out.prob)))<=tol;
      }
      if(std::isnan(fixed_pi) && out.prob==1) {
        out.pi=zeros/n;
        resolved=resolved && binomial_accuracy::ratio_accuracy(zeros,n,out.pi,tol);
      }
      if(!resolved) {
        out.status=ZibStatus::IterationFailure;out.accuracy_failure=true;record_accuracy(out,tol,{out.size,out.prob,out.pi},{0,1,1});
        out.prob=searched_prob;out.pi=searched_pi;out.logLik=searched_ll;
        record_accuracy(out,tol,{out.size,out.prob,out.pi},{0,std::isnan(fixed_prob)?1.:0.,std::isnan(fixed_pi)?1.:0.});
        if(std::isnan(fixed_prob) && fixed_pi==0) {
          const auto exact=binomial_accuracy::divide(binomial_accuracy::Pair(S),binomial_accuracy::Pair(n*out.size));
          const double nearest=exact.hi+exact.lo;
          const double attainable=binomial_accuracy::magnitude(binomial_accuracy::add(exact,binomial_accuracy::Pair(-nearest)));
          out.stop_detail.attainable_tol=attainable;
          out.stop_detail.accuracy_stop=tol<attainable?AccuracyStop::Tolerance:AccuracyStop::None;
        }

        binomial_certificate_detail::witness(out.stop_detail,{out.size,out.prob,out.pi},out.logLik,false);
        return out;
      }
      out.logLik=0;
      for(int v:x) {
        if(v==0)out.logLik+=special::log_sum_exp(std::log(out.pi),std::log1p(-out.pi)+out.size*std::log1p(-out.prob));
        else out.logLik+=std::log1p(-out.pi)+zero_detail::bin_logpmf(v,out.size,out.prob);
      }
    }
    return out;
  };
  // Holding inflation at zero, or observing no zeros, reduces to ordinary
  // binomial profiling. Held nonzero inflation adds only a constant in
  // the latter case; free inflation is then maximized at zero.
  bool nozeros=x.size()>0;for(int v:x)if(v==0)nozeros=false;
  if(std::isnan(fixed_size) && std::isnan(fixed_prob) &&
     (fixed_pi==0 || (nozeros && (std::isnan(fixed_pi) || (fixed_pi>=0 && fixed_pi<1)))) &&
     x.size()>0 && maxit>=1 && tol>0 && std::isfinite(tol)) {
    const double pi=std::isnan(fixed_pi)?0:fixed_pi;
    const double shift=nozeros?x.size()*std::log1p(-pi):0;
    const auto f=binom_mle(x,NAN,tol,maxit);
    ZibResult out{f.size,f.prob,pi,f.logLik+shift,f.iterations,ZibStatus::IterationFailure};
    if(f.status==BinomStatus::Ok) {
      out.status=ZibStatus::Ok;
      out.certified=f.certified;
      out.unique=f.unique;
      out.singleton_proved=f.singleton_proved;
      out.maximizers=zib_fit_detail::binomial_maximizers(f.maximizers,pi);
      // Keep the delegate's search, but evaluate its returned coefficients
      // with the same stable mass used by the other inflation profiles.
      out.logLik=shift;
      for(int v:x)out.logLik+=zero_detail::bin_logpmf(v,out.size,out.prob);
    }
    if(f.status==BinomStatus::InvalidInput)out.status=ZibStatus::InvalidInput;
    if(f.status==BinomStatus::Underdispersed) {
      out.status=ZibStatus::ZipLimit;
      out.stop_detail=discrete_face(StopModel::Zip,{f.stop_detail.limit_coef[0],pi},f.stop_detail.limit_loglik+shift);
      out.stop_detail.loglik_upper=out.stop_detail.limit_loglik+4096*std::numeric_limits<double>::epsilon()*(1+std::abs(out.stop_detail.limit_loglik));
    } else if(out.status==ZibStatus::IterationFailure) {
      binomial_certificate_detail::witness(out.stop_detail,{out.size,out.prob,pi},out.logLik,f.stop_detail.budget_exhausted);
    }
    return out.certified ? checked_precision(out) : out;
  }
  // The support {0,1} is saturated at size one, even with inflation held.
  if((std::isnan(fixed_size)||fixed_size==1) && std::isnan(fixed_prob) && x.size()>0 && maxit>1 && tol>0 && std::isfinite(tol)) {
    bool binary=true;double sum=0;for(int v:x){binary=binary && v>=0 && v<=1;sum+=v;}
    if(binary && sum>0 && (std::isnan(fixed_pi)||(fixed_pi>=0 && fixed_pi<1))) {
      const double pi=std::isnan(fixed_pi)?0:fixed_pi;
      const double p=std::min(1.,sum/(x.size()*(1-pi)));
      double ll=sum*std::log((1-pi)*p);
      if(sum<x.size())ll+=(x.size()-sum)*std::log(1-(1-pi)*p);
      return checked_precision({1,p,pi,ll,0,ZibStatus::Ok});
    }
  }
  bool candidate_ready=false;
  auto checked = [&]() -> ZibResult {
  auto best=zib_fit_detail::zib_mle_proposal(x,tol,maxit,fixed_size,fixed_prob,fixed_pi);
  // Only a successful fixed-size solve can supply the finite fallback.
  if(std::isnan(fixed_size) && std::isnan(fixed_prob) && x.size()>0 &&
     best.status!=ZibStatus::InvalidInput && best.status!=ZibStatus::InvalidSize &&
     std::isfinite(best.size) && std::isfinite(best.logLik)) {
    const auto finite=zib_fit_detail::zib_mle_proposal(x,tol,maxit,best.size,NAN,fixed_pi);
    candidate_ready=finite.status==ZibStatus::Ok;
    if(!candidate_ready) {
      int observed=0;for(int v:x)observed=std::max(observed,v);
      double value=-INFINITY;
      std::int64_t remaining=enumeration_budget(maxit),cost=static_cast<std::int64_t>(x.size());
      for(int v:x)cost+=v;
      for(std::int64_t j=0;j<solver_budget(maxit);++j) {
        if(cost>remaining)break;
        remaining-=cost;
        const auto f=zib_fit_detail::zib_mle_proposal(x,tol,maxit,observed+double(j),NAN,fixed_pi);
        if(f.status!=ZibStatus::Ok || !std::isfinite(f.logLik))continue;
        if(f.logLik>value) {
          value=f.logLik;best.size=f.size;best.prob=f.prob;best.pi=f.pi;best.logLik=f.logLik;
          candidate_ready=true;
        }
      }
    }
    if(candidate_ready && best.status==ZibStatus::IterationFailure) {
      best.status=ZibStatus::Ok;best.certified=false;return best;
    }
  }
  if(!std::isnan(fixed_size)||!std::isnan(fixed_prob)||x.size()==0) {
    if(best.status==ZibStatus::IterationFailure)
      binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,best.stop_detail.budget_exhausted);
    return best;
  }
  int mx=0;double sum=0;for(int v:x){mx=std::max(mx,v);sum+=v;}
  if(sum==0 || mx==1)return best;
  if(best.status==ZibStatus::InvalidInput || best.status==ZibStatus::InvalidSize)return best;
  if(best.status==ZibStatus::IterationFailure) {
    binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,false);return best;
  }
  candidate_ready=candidate_ready && std::isfinite(best.logLik) && best.size>=0 && best.prob>=0 && best.prob<=1 && best.pi>=0 && best.pi<=1;
  binomial_certificate_detail::Work work{0,0,maxit};
  if(best.status==ZibStatus::ZipLimit || best.status==ZibStatus::FaceTie) {
    const double face_upper=best.stop_detail.loglik_upper;
    bool exhausted=false;
    double end=zib_fit_detail::signed_zip_cutoff(x,work,exhausted);
    if(!std::isfinite(end) && !exhausted && !work.numerical && !std::isnan(fixed_pi))
      end=zib_fit_detail::localized_zip_cutoff(x,fixed_pi,best.stop_detail.limit_loglik,work,exhausted);
    if(!std::isfinite(end) && !exhausted && !work.numerical && std::isnan(fixed_pi) &&
       best.stop_detail.limit_coef[1]==0) {
      const auto base=binom_mle(x,NAN,tol,maxit);
      if(base.status==BinomStatus::Underdispersed)
        end=zib_fit_detail::boundary_zip_cutoff(x,best.stop_detail.limit_loglik,work,exhausted);
      else if(base.status==BinomStatus::Ok) {
        // A finite binomial fit is a witness on the pi=0 face. The
        // inflated profile still has to be covered to prove global optimality.
        best={base.size,base.prob,0,base.logLik,base.iterations,ZibStatus::Ok};
        best.certified=false;
        candidate_ready=true;
      }
      else {
        best.status=ZibStatus::IterationFailure;
        binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,base.stop_detail.budget_exhausted);return best;
      }
    }
    if(exhausted || work.numerical) {
      best.status=ZibStatus::IterationFailure;
      binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,exhausted);return best;
    }
    if(std::isfinite(end)) {
      bool finite_seen=false;
      const auto covered=binomial_certificate_detail::cover_face(x,mx,end,best.stop_detail.limit_loglik,work,[&](double N) {
        const auto f=zib_fit_detail::zib_mle_proposal(x,tol,maxit,N,NAN,fixed_pi);
        if(f.status!=ZibStatus::Ok || !f.certified)return double(NAN);
        if(!finite_seen || f.logLik>best.logLik) {best.size=f.size;best.prob=f.prob;best.pi=f.pi;best.logLik=f.logLik;}
        finite_seen=true;return f.logLik;
      });
      if(covered==binomial_certificate_detail::FaceCoverage::Face) {
        binomial_certificate_detail::certified_face(best.stop_detail,{best.size,best.prob,best.pi},best.logLik);
        if(std::isfinite(face_upper))best.stop_detail.loglik_upper=std::max(best.stop_detail.loglik_upper,face_upper);
        return best;
      }
      if(covered==binomial_certificate_detail::FaceCoverage::Finite) {
        best.status=ZibStatus::Ok;best.stop_detail={};
      } else {
        if(covered==binomial_certificate_detail::FaceCoverage::Failure)best.status=ZibStatus::IterationFailure;
        binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,
          covered==binomial_certificate_detail::FaceCoverage::Failure && !work.numerical,
          covered==binomial_certificate_detail::FaceCoverage::Unresolved);return best;
      }
    }
  }
  // Dropping the nonnegative-inflation constraint gives the factorised
  // zero-modified upper bound. Equality at an admissible ZIP face certifies
  // the constrained family as well, without imposing the branch on a mesh.
  if(best.status==ZibStatus::ZipLimit && std::isnan(fixed_pi)) {
    std::vector<int> positive;for(int v:x)if(v>0)positive.push_back(v);
    const auto f=ztbinom_mle({positive.data(),positive.size()},tol,maxit);
    if(f.status==ZtbinomStatus::IterationFailure) {
      best.status=ZibStatus::IterationFailure;
      binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,f.stop_detail.budget_exhausted);return best;
    }
    const double z=(x.size()-positive.size())/double(x.size());
    double shift=positive.size()*std::log1p(-z);
    if(z>0)shift+=(x.size()-positive.size())*std::log(z);
    const double margin=1e-9*x.size()+4096*std::numeric_limits<double>::epsilon()*(1+std::abs(best.stop_detail.limit_loglik));
    if(f.status==ZtbinomStatus::PoissonLimit && !f.stop_detail.comparison_tie &&
       std::isfinite(f.stop_detail.loglik_upper) &&
       best.stop_detail.limit_coef[1]>0 &&
       std::exp(-f.stop_detail.limit_coef[0])+8192*std::numeric_limits<double>::epsilon()*(1+z)<z &&
       std::abs(f.stop_detail.limit_loglik+shift-best.stop_detail.limit_loglik)<margin &&
       std::abs(f.stop_detail.limit_coef[0]-best.stop_detail.limit_coef[0])<tol*(1+best.stop_detail.limit_coef[0])) {
      // Retain a freshly checked finite witness from the covered prefix,
      // rather than a tiny-probability proposal at an enormous searched size.
      best.stop_detail.loglik_upper=f.stop_detail.loglik_upper+shift;
      for(const auto& candidate:f.stop_detail.candidates)if(candidate.model==StopModel::None) {
        const auto finite=zib_fit_detail::zib_mle_proposal(x,tol,maxit,candidate.coef[0],NAN,NAN);
        if(finite.status==ZibStatus::Ok) {
          best.size=finite.size;best.prob=finite.prob;best.pi=finite.pi;best.logLik=finite.logLik;
          binomial_certificate_detail::certified_face(best.stop_detail,{best.size,best.prob,best.pi},best.logLik);
          best.stop_detail.loglik_upper=std::max(best.stop_detail.loglik_upper,f.stop_detail.loglik_upper+shift);
          break;
        }
      }
      return best;
    }
  }
  // A face is a witness, never a J7a proof that no finite size wins.
  if(best.status!=ZibStatus::Ok) {
    binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,false,true);return best;
  }
  if(best.logLik==0)return best;
  const double end=binomial_certificate_detail::cutoff(x,0,INFINITY,true,fixed_pi,best.logLik,work);
  if(std::isfinite(end) && best.size>=end)work.numerical=true;
  if(!std::isfinite(end) || work.numerical) {
    best.status=ZibStatus::IterationFailure;
    binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,!work.numerical);return best;
  }
  double incumbent=best.logLik;
  const bool complete=binomial_certificate_detail::cover(x,mx,end,incumbent,work,[&](double N) {
    const auto f=zib_fit_detail::zib_mle_proposal(x,tol,maxit,N,NAN,fixed_pi);
    if(f.status!=ZibStatus::Ok || !f.certified)return double(NAN);
    if(f.logLik>best.logLik)best=f;
    return f.logLik;
  });
  if(!complete) {
    best.status=ZibStatus::IterationFailure;
    binomial_certificate_detail::witness(best.stop_detail,{best.size,best.prob,best.pi},best.logLik,!work.numerical);
  }
  // Integer coverage does not close an unresolved probability-root enclosure.
  return best;
  };
  auto best=checked();
  if(candidate_ready && best.status!=ZibStatus::Ok &&
     (best.stop_detail.comparison_tie || !std::isfinite(best.stop_detail.loglik_upper)) &&
     std::isfinite(best.logLik) && best.size>=0 && best.prob>=0 && best.prob<=1 && best.pi>=0 && best.pi<=1) {
    best.status=ZibStatus::Ok;best.certified=false;
  }
  return checked_precision(best);
}

inline ZibResult zib_mle(ispan x,double tol=1e-10,int maxit=200,
    double fixed_size=NAN,double fixed_prob=NAN,double fixed_pi=NAN) {
  auto r=zib_mle_search(x,tol,maxit,fixed_size,fixed_prob,fixed_pi);
  if(std::isfinite(r.logLik))r.evaluation_failure=false;
  if(r.status==ZibStatus::Ok && !std::isfinite(r.logLik)) {r.status=ZibStatus::IterationFailure;r.evaluation_failure=true;r.stop_detail.loglik_upper=INFINITY;}
  if(r.status!=ZibStatus::Ok)return r;
  // With size held, a free inflation parameter profiles to either the
  // ordinary binomial or the strictly concave positive-count likelihood.
  // Holding prob instead leaves a Bernoulli zero-indicator equation.
  r.singleton_proved=r.singleton_proved || (std::isfinite(fixed_size) &&
      (std::isfinite(fixed_prob) || std::isnan(fixed_pi) || fixed_pi==0));
  if(r.size==1 && r.prob==1 &&
      std::all_of(x.begin(),x.end(),[](int v){return v==1;}))
    r.singleton_proved=true;
  if(!x.empty() && std::all_of(x.begin(),x.end(),[](int v){return v==0;})) {
    const bool fs=std::isnan(fixed_size),fp=std::isnan(fixed_prob),fi=std::isnan(fixed_pi);
    const int free_count=int(fs)+int(fp)+int(fi);
    r.unique=free_count==0 || (free_count==1 &&
      !(fs && (fixed_prob==0 || fixed_pi==1)) &&
      !(fp && (fixed_size==0 || fixed_pi==1)) &&
      !(fi && (fixed_size==0 || fixed_prob==0)));
    r.singleton_proved=r.unique;
  }
  if(r.size==1 && std::isnan(fixed_prob) && std::isnan(fixed_pi) &&
     std::all_of(x.begin(),x.end(),[](int v){return v<=1;}) &&
     !std::all_of(x.begin(),x.end(),[](int v){return v==1;}))r.unique=false;
  return r;
}

} // namespace cppunivariate

namespace cppunivariate {
inline bool family_point(const ZibResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]);
}
// FaceTie lists ZIP face candidates only (the finite-size escape is proved).
inline bool accurate_point(const ZibResult&, const FitCandidate&) { return false; }
inline FitOutcome outcome(const ZibResult& r) {
  if(r.evaluation_failure)return FitOutcome::failure(OutcomeReason::Evaluation);
  if(r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)return FitOutcome::failure(OutcomeReason::Tolerance);
  if(r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)return FitOutcome::failure(OutcomeReason::Conditioning);
  if(r.accuracy_failure)return FitOutcome::failure(OutcomeReason::NoConvergence);
  if(r.status!=ZibStatus::Ok) {
    if(r.stop_detail.budget_exhausted)return FitOutcome::budget();
    if(r.stop_detail.comparison_tie)return FitOutcome::failure(OutcomeReason::Unresolved);
  }
  switch(r.status) {
    case ZibStatus::Ok:
      if (!r.unique) return FitOutcome::estimate(r.certified, false);
      return r.singleton_proved ? FitOutcome::singleton(r.certified)
                                : FitOutcome::unknown_cardinality(r.certified);
    case ZibStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case ZibStatus::InvalidSize: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case ZibStatus::ZipLimit:
      if(r.stop_detail.limit_model != StopModel::Zip ||
         !valid_stop_coefficients(StopModel::Zip, r.stop_detail.limit_coef) ||
         !std::isfinite(r.stop_detail.limit_loglik) ||
         !std::isfinite(r.stop_detail.loglik_upper) ||
         r.stop_detail.loglik_upper < r.stop_detail.limit_loglik)
        return FitOutcome::failure(OutcomeReason::Unresolved);
      return FitOutcome::limit(true);
    case ZibStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case ZibStatus::FaceTie: return comparison_outcome_of(r);
  }
  return {};
}
} // namespace cppunivariate
