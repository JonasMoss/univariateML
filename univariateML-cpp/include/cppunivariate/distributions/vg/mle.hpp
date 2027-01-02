#pragma once
#include "../../core/libm.hpp"
#include "dpqr.hpp"
#include "../gh/likelihood.hpp"
#include "limits.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"

namespace cppunivariate {

enum class VgStatus {
  Ok, Unbounded, InvalidInput, InvalidArgument, Unresolved,
  IterationFailure, NumericalFailure, Budget, GammaLimit, ExponentialLimit, NormalLimit
};

struct VgResult {
  double lambda=NAN, alpha=NAN, beta=NAN, mu=NAN, logLik=NAN;
  int iterations=0;
  VgStatus status=VgStatus::NumericalFailure;
  StopDetail stop_detail;
  MaximizerSet maximizers{};
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
};

inline FitOutcome outcome(const VgResult& result) { return result.decision; }

namespace vg_detail {

// The location maximum at index one is the empirical quantile set
// at (alpha-beta)/(2 alpha). Compare ranks before taking a quotient.
inline std::pair<double,double> locations(span x,double a,double b) {
  std::vector<double> data(x.begin(),x.end());
  std::sort(data.begin(),data.end());
  namespace tw=special::three_word;
  const double n=data.size();
  int e;
  const double u=std::frexp(a,&e), v=std::ldexp(b,-e);
  for (std::size_t i=1;i<data.size();++i) {
    const auto slope=tw::add(tw::multiply({2.*i-n},{u}),tw::multiply({n},{v}));
    if (slope.high>0) return {data[i-1],data[i-1]};
    if (slope.high==0) {
      if (b!=0 && v==0) {
        const double point=b>0 ? data[i-1] : data[i];
        return {point,point};
      }
      return {data[i-1],data[i]};
    }
  }
  return {data.back(),data.back()};
}

// The beta score is mean(x-mu) - 2 lambda beta/(alpha^2-beta^2).
inline Real tilt(Real y,Real l,Real a) {
  const Real u=y*a;
  return a*(u/(std::hypot(l,u)+l));
}

// Equal counts at two knots give the same alpha score at either knot.
// In z = alpha * gap it is strictly decreasing and has a known bracket.
inline double balanced_alpha(double p,double beta,double low,double high,int maxit,int& iterations) {
  Real gap=Real(high)-low;
  const bool halve=!std::isfinite(gap);
  if (halve) gap=high/2-low/2;
  const Real k=std::abs(beta)*gap*(halve ? 2 : 1);
  Real left=std::max(k,1+Real(p)),right=2+2*k;
  if (!std::isfinite(right)) return NAN;
  while (right-left>left*5e-13) {
    if (iterations>=solver_budget(maxit)) return NAN;
    ++iterations;
    const Real z=left+(right-left)/2;
    // q(z) = z K_(nu-1)(z)/K_nu(z) = z^2 E[1/W | Y=z] for alpha=1.
    const gh_detail::Moments post(gh_detail::mixing(p-.5,std::log(z),0));
    const Real q=(-2*post.mean[2]*z)*z;
    if (!std::isfinite(q) || !(q>0)) return NAN;
    const Real score=1+2*p*(k/(z-k))*(k/z)/(1+k/z)-q/2;
    if (score>0) left=z;
    else right=z;
  }
  return (left+(right-left)/2)*(halve ? Real(.5) : Real(1))/gap;
}

// Every nonzero distance has the same sign before taking absolute
// values. A binary scale keeps the sum bounded without rounding
// each distance by division through an arbitrary sample extreme.
inline VgResult one_sided(span x,double lambda,double mu,double far,bool reflect) {
  VgResult r;
  Real scale=std::abs(Real(far)-mu);
  const bool halve=!std::isfinite(scale);
  if (halve) scale=std::abs(far/2-mu/2);
  const int exponent=std::ilogb(scale);
  scale=std::scalbn(Real(1),exponent);
  Real sum=0,logs=0;
  for (double v:x) {
    const Real y=std::abs(Real(v)-mu);
    const Real half=std::abs(Real(v)/2-Real(mu)/2);
    sum+=(halve ? half : y)/scale;
    if (lambda!=1) logs+=std::isfinite(y) ? std::log(y) : std::log(half)+std::log(Real(2));
  }
  int e;
  const Real fraction=std::frexp(Real(lambda),&e);
  const Real rate=std::scalbn(fraction*x.size()/sum,e-exponent-int(halve));
  const Real ll=x.size()*(lambda*(std::log(rate)-1)-libm::lgamma(Real(lambda)))+(lambda-1)*logs;
  if (lambda==1)
    r.stop_detail=limit_detail({mu,double(rate)},ll,
        reflect ? StopModel::ReflectedExp : StopModel::TranslatedExp);
  else
    r.stop_detail=limit_detail({mu,lambda,double(rate)},ll,
        reflect ? StopModel::ReflectedGamma : StopModel::TranslatedGamma);
  if (r.stop_detail.candidates.empty()) return r;
  r.status=lambda==1 ? VgStatus::ExponentialLimit : VgStatus::GammaLimit;
  r.decision=FitOutcome::limit();
  return r;
}

} // namespace vg_detail

inline VgResult vg_mle(span x,double lambda=NAN,double alpha=NAN,double beta=NAN,
                       double mu=NAN,double tol=1e-10,int maxit=200) {
  namespace g=gh_detail;
  VgResult r;
  const auto fail=[&](VgStatus status,OutcomeReason why) {
    r.status=status;
    r.decision=status==VgStatus::Unbounded ? FitOutcome::nonexistence(why) :
               status==VgStatus::Budget ? FitOutcome::budget() : FitOutcome::failure(why);
    return r;
  };
  const g::Mask free{{std::isnan(lambda),std::isnan(alpha),std::isnan(beta),false,std::isnan(mu)}};
  const auto count=std::count(free.begin(),free.end(),true);
  if (std::isinf(lambda) || std::isinf(alpha) || std::isinf(beta) || std::isinf(mu)
      || lambda<=0 || alpha<=0 || alpha<=std::abs(beta)
      || (count && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(VgStatus::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty()) return fail(VgStatus::InvalidInput,OutcomeReason::InvalidInput);
  bool hit=free[4];
  double low=x[0], high=x[0];
  for (double v:x) {
    if (!std::isfinite(v)) return fail(VgStatus::InvalidInput,OutcomeReason::InvalidInput);
    hit=hit || v==mu;
    low=std::min(low,v);
    high=std::max(high,v);
  }
  const std::size_t n=x.size();
  const auto spread=g::sample_scale(x);
  const g::Real center=spread.center;
  const bool constant=low==high;
  // At an extreme knot one gamma rate can diverge while the other
  // stays fixed. The density at the knot grows as rate^(1-lambda)
  // and all other observations approach the positive gamma density.
  const bool endpoint=free[4] || mu==low || mu==high;
  // When the location is held off a constant sample, two gamma
  // variables of increasing shape can still concentrate at that offset.
  if ((hit && (free[0] || lambda<=.5 || (constant && free[1]))) ||
      (endpoint && lambda<1 && free[1] && free[2]) ||
      (constant && free[0] && free[1] && free[2]))
    return fail(VgStatus::Unbounded,OutcomeReason::Unbounded);

  if (free[1] && free[2] && lambda<=1) {
    // The decreasing gamma density strictly dominates its convolution
    // with the reflected gamma on the supported side.
    if (mu<=low) return vg_detail::one_sided(x,lambda,mu,high,false);
    if (mu>=high) return vg_detail::one_sided(x,lambda,mu,low,true);
    if (free[4]) {
      // Only the Laplace case reaches here. At an endpoint median,
      // mean absolute distance gives a sharp bound for both rates.
      const auto half=std::ptrdiff_t((n+1)/2);
      const bool left=std::count(x.begin(),x.end(),low)>=half;
      const bool right=std::count(x.begin(),x.end(),high)>=half;
      if (left || right) {
        r=vg_detail::one_sided(x,1,left ? low : high,left ? high : low,!left);
        if (left && right && r.status==VgStatus::ExponentialLimit) {
          const auto& detail=r.stop_detail;
          const double ll=detail.limit_loglik;
          r.stop_detail.candidates.push_back({{high,detail.limit_coef[1]},ll,ll,StopModel::ReflectedExp});
        }
        return r;
      }
    }
  }

  bool certified=count==0, unique=true;
  const bool finite_cusp=free[4] && lambda>.5 && lambda<1;
  const bool balanced=finite_cusp && !constant && n%2==0 &&
      std::count(x.begin(),x.end(),low)==std::ptrdiff_t(n/2) &&
      std::count(x.begin(),x.end(),high)==std::ptrdiff_t(n/2);
  if (finite_cusp && (constant || balanced)) {
    // Strict log convexity between observations leaves only the knots.
    // With equal counts reflection preserves the radial part exactly.
    if (free[1]) {
      // The unbounded cases above leave only a held tilt and two knots.
      alpha=vg_detail::balanced_alpha(lambda,beta,low,high,maxit,r.iterations);
      if (!(alpha>std::abs(beta) && std::isfinite(alpha))) {
        if (r.iterations>=solver_budget(maxit))
          return fail(VgStatus::IterationFailure,OutcomeReason::NoConvergence);
        return r;
      }
    } else if (free[2]) {
      // Don't round a subnormal gap to zero before scaling it.
      const g::Real gap=g::Real(high)-low;
      const g::Real u=!std::isfinite(gap) ? (high/2-low/2)*g::Real(alpha) :
          alpha>=1 ? gap*(g::Real(alpha)/2) : gap*alpha/2;
      beta=alpha*(u/(std::hypot(g::Real(lambda),u)+lambda));
      if (!(beta>=0 && beta<alpha)) return r;
    }
    mu=beta<0 ? high : low;
    unique=constant || (!free[2] && beta!=0);
    if (!unique) {
      Point points[2];
      points[0].estimate.values={lambda,alpha,beta,low};
      points[1].estimate.values={lambda,alpha,-beta,high};
      r.maximizers.dimension=4;
      r.maximizers.arbitrary_choice=true;
      if (r.maximizers.add_points({points,2})!=MaxsetStatus::Ok) return r;
    }
    certified=true;
  } else if (lambda==1 && !free[2] && (!free[1] || beta==0)) {
    const auto bounds=free[4] ? vg_detail::locations(x,free[1] ? 1 : alpha,beta)
                              : std::make_pair(mu,mu);
    if (free[4]) mu=interval_midpoint(bounds.first,bounds.second);
    unique=bounds.first==bounds.second;
    if (free[1]) {
      g::Real mad=0;
      for (double v:x) mad+=std::abs(g::Real(v)-mu);
      alpha=n/mad;
    }
    if (!unique) {
      Box box;
      box.axes={fixed(1),fixed(alpha),fixed(beta),interval(bounds.first,bounds.second,true,true)};
      box.axes[1].range.lower_rounded=box.axes[1].range.upper_rounded=free[1];
      r.maximizers.dimension=4;
      r.maximizers.add_box(box);
    }
    certified=true;
  } else if (count==1 && free[2]) {
    beta=vg_detail::tilt(center-mu,lambda,alpha);
    certified=true;
  } else if (count) {
    const g::Real unit=constant ? (free[4] || mu==x[0] ? 1 : std::abs(center-mu)) : spread.sd;
    if (!(unit>0 && std::isfinite(unit))) return r;
    std::vector<g::Real> y;
    y.reserve(n);
    for (double v:x) y.push_back(constant ? (v-center)/unit : spread.standardize(v));
    const int cap=static_cast<int>(solver_budget(maxit));
    const bool knots=free[4] && lambda<=1;
    auto active=free;
    active[4]=free[4] && !knots;
    std::vector<double> locations;
    if (knots) {
      locations.assign(x.begin(),x.end());
      std::sort(locations.begin(),locations.end());
      locations.erase(std::unique(locations.begin(),locations.end()),locations.end());
      if (locations.size()>std::size_t(enumeration_budget(cap))/n)
        return fail(VgStatus::Budget,OutcomeReason::None);
    } else locations.push_back(mu);

    // Finite fits compete with the limits listed in the dossier. Beside a
    // limit that finite laws improve, start one more search.
    const auto limit=vg_detail::best_limit(x,lambda,alpha,beta,mu);
    const g::Real limit_value=limit.ll/n+std::log(unit);   // per observation

    g::Search search;
    g::Real witness=-INFINITY;
    double knot=NAN;
    for (double location:locations) {
      const auto m=active[4] ? 0 : (location-center)/unit;
      const auto before=search.value;
      for (g::Real l:{2.,.5,5.}) {
        if (!free[0]) l=lambda;
        g::Real b=free[2] ? 0 : beta*unit;
        g::Real a=free[1] ? std::hypot(b,std::sqrt(2*l)) : alpha*unit;
        if (free[2]) b=vg_detail::tilt(-m,l,a);
        const auto start_mu=active[4] ? -2*l*b/((a-b)*(a+b)) : m;
        g::Point p{{l,a,b,0,start_mu}};
        if (l==1 && free[1] && free[2] && !active[4] && !free[0]) {
          // At an end knot a one-sided exponential limit competes
          // with the interior knot solutions.
          g::Real pos=0,neg=0;
          for (auto v:y) {
            pos+=std::max(v-m,g::Real(0));
            neg+=std::max(m-v,g::Real(0));
          }
          if (pos==0 || neg==0) {
            witness=std::max(witness,-1-std::log((pos+neg)/n));
            break;
          }
          const auto u=std::sqrt(pos/n), v=std::sqrt(neg/n);
          p[1]=1/(2*u*v);
          p[2]=p[1]*(u-v)/(v+u);
        }
        if (g::interior(p,true)) {
          if (knots && !free[1]) {
            const auto value=g::loglik(y,p,true);
            if (value>search.value) {search.best=p; search.value=value;}
          } else search.run(y,p,active,std::max(tol,1e-12),cap);
        }
        if (!free[0]) break;
      }
      if (knots && search.value>before) knot=location;
    }
    if (limit.improvable) {
      const g::Real l=limit.coef[1],rate=limit.coef[2]*unit;
      const int side=limit.model==StopModel::TranslatedGamma ? 1 : -1;
      for (g::Real ratio:{4,32}) {
        const g::Real a=rate*(1+ratio)/2,b=side*rate*(ratio-1)/2;
        const g::Real m=(limit.coef[0]-center)/unit+(active[4] ? side*l/(ratio*rate) : 0);
        const g::Point p{{l,a,b,0,m}};
        if (g::interior(p,true)) search.run(y,p,active,std::max(tol,1e-12),cap);
      }
    }
    r.iterations=search.iterations;
    const auto reached=std::max(search.value,search.witness);
    // Without a finite fit, a search that drifted into the limit may equal it
    // to rounding.
    const auto slack=1e-12*(1+std::abs(reached));
    if (!limit.coef.empty() &&
        limit_value>reached+(std::isfinite(search.value) ? slack : -slack)) {
      if (limit.improvable) return fail(VgStatus::Unresolved,OutcomeReason::Unresolved);
      if (limit.unresolved_threshold)
        return fail(VgStatus::NumericalFailure,OutcomeReason::Conditioning);
      r.stop_detail=limit_detail(limit.coef,limit.ll,limit.model);
      if (r.stop_detail.candidates.empty()) return r;
      r.status=limit.model==StopModel::Norm ? VgStatus::NormalLimit : VgStatus::GammaLimit;
      r.decision=FitOutcome::limit(false);
      return r;
    }
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(VgStatus::IterationFailure,OutcomeReason::NoConvergence);
      return fail(VgStatus::Unresolved,OutcomeReason::Unresolved);
    }
    if (witness>=search.value || search.witness>search.value+1e-12*(1+std::abs(search.value)))
      return fail(VgStatus::Unresolved,OutcomeReason::Unresolved);
    if (free[0]) lambda=search.best[0];
    if (free[1]) alpha=search.best[1]/unit;
    if (free[2]) beta=search.best[2]/unit;
    if (free[4]) mu=knots ? knot : double(center+unit*search.best[4]);
  }
  if (!vg_detail::valid(lambda,alpha,beta,mu)) return r;
  r.lambda=lambda; r.alpha=alpha; r.beta=beta; r.mu=mu;
  g::Real value=0;
  for (double v:x) value+=distributions::dvg(v,lambda,alpha,beta,mu,true);
  r.logLik=value;
  if (!std::isfinite(r.logLik)) return r;
  if (r.iterations) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{lambda,alpha,beta,mu},{free[0] ? lambda : 0,
        free[1] ? alpha : 0,free[2] ? alpha : 0,free[4] ? 1/alpha : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None)
      return fail(VgStatus::NumericalFailure,OutcomeReason::Tolerance);
  }
  r.status=VgStatus::Ok;
  r.decision=certified ? FitOutcome::estimate(true,unique) : FitOutcome::undetermined();
  return r;
}

} // namespace cppunivariate
