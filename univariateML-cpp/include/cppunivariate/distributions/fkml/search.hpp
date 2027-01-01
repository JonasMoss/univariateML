#pragma once

// Candidate generator for the FKML likelihood. Free location and scale
// are recovered from the two outer probability gaps. A mesh termination
// alone provides no accuracy guarantee. Only the independent checks in
// restricted.hpp or a global uniform proof can promote a candidate.
#include "../../core/libm.hpp"
#include <cppunivariate/distributions/fkml/dpqr.hpp>
#include <cppunivariate/distributions/fkml/global_uniform.hpp>
#include "trial.hpp"
#include <cppunivariate/core/outcome.hpp>

#include <array>
#include <string>

namespace cppunivariate {
namespace fkml {

enum class FitStatus { invalid, unbounded, unresolved, exact_uniform, uncertified, budget, failed,
                       infeasible, uniform_interval, certified, local };

inline std::string status_name(FitStatus status) {
  switch (status) {
    case FitStatus::infeasible: return "infeasible";
    case FitStatus::uniform_interval: return "uniform_interval";
    case FitStatus::invalid: return "invalid";
    case FitStatus::unbounded: return "unbounded";
    case FitStatus::unresolved: return "unresolved";
    case FitStatus::certified: return "certified";
    case FitStatus::local: return "local";
    case FitStatus::exact_uniform: return "exact_uniform";
    case FitStatus::uncertified: return "uncertified";
    case FitStatus::budget: return "budget";
    default: return "failed";
  }
}

struct FitResult {
  FitStatus status = FitStatus::failed;
  double mu = NAN, sigma = NAN, a = NAN, b = NAN, loglik = NAN;
  int evaluations = 0;
  // The closed interval has endpoints mu_lower + mu_lower_error and
  // mu_upper + mu_upper_error in exact arithmetic. Only for uniform_interval.
  double mu_lower = NAN, mu_upper = NAN, mu_lower_error = NAN, mu_upper_error = NAN;
};

inline FitOutcome outcome(const FitResult &fit) {
  switch (fit.status) {
    case FitStatus::infeasible: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case FitStatus::uniform_interval: return FitOutcome::estimate(true,false);
    case FitStatus::invalid: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case FitStatus::unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case FitStatus::unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case FitStatus::certified: return FitOutcome::singleton(true);
    case FitStatus::exact_uniform: return FitOutcome::singleton(true);
    case FitStatus::local: return FitOutcome::undetermined();
    case FitStatus::uncertified:
      return {OutcomeKind::Failure, OutcomeReason::NoConvergence, false, false, false};
    case FitStatus::budget: return FitOutcome::budget();
    default: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
}

namespace fit_detail {

// Take the logarithm after forming the width to avoid cancellation at
// sigma = 1/2. Split only when doubling the radius could overflow.
inline double uniform_loglik(std::size_t n, double sigma) {
  const long double s=sigma;
  const auto width_log=s>std::numeric_limits<long double>::max()/2 ?
      std::log(s)+std::log(2.L) : std::log(2*s);
  return -static_cast<long double>(n)*width_log;
}

// Empty tails p = F(min), v = 1-F(max) and observed mass w = 1-p-v.
// Use log(p/w), log(v/w). Given the two shapes, quantile interpolation
// fixes location and scale. At a=1 the density decreases, so increasing
// location up to left contact improves any noncontact fit. Reflect at b=1.
struct Point {
  std::array<double,4> z{}; // left log ratio, right log ratio, a, b
  double value = -INFINITY;
  double mu = NAN, sigma = NAN;
};

struct Search {
  span x;
  double left, right;
  int limit, used = 0;
  bool stopped = false;

  void evaluate(Point &p) {
    p.value = -INFINITY;
    if (used >= limit) { stopped = true; return; }
    ++used;
    const double a = p.z[2], b = p.z[3];
    if (std::abs(a)>1 || std::abs(b)>1) return;
    const long double l = a==1 ? 0 : std::exp(static_cast<long double>(p.z[0]));
    const long double r = b==1 ? 0 : std::exp(static_cast<long double>(p.z[1]));
    const long double den = 1+l+r;
    if (!std::isfinite(den) || (a!=1 && !l) || (b!=1 && !r)) return;
    const long double ql = a==1 ? -1 :
        fkml_detail::transform(-std::log1p((1+r)/l),a) -
        fkml_detail::transform(-std::log1p(l/(1+r)),b);
    const long double qr = b==1 ? 1 :
        fkml_detail::transform(-std::log1p(r/(1+l)),a) -
        fkml_detail::transform(-std::log1p((1+l)/r),b);
    if (!(qr>ql)) return;
    const long double scale = (static_cast<long double>(right)-left)/(qr-ql);
    p.sigma = scale;
    p.mu = std::abs(ql)<=std::abs(qr) ? libm::fma(-scale,ql,left)
                                     : libm::fma(-scale,qr,right);
    if (!fkml_detail::valid(p.mu,p.sigma,a,b)) return;
    // Rounding a contact can put data outside the fitted support.
    // Expand the radius to the next feasible double and score that fit.
    if (a==1 || b==1) {
      const long double need = std::max(a==1 ? static_cast<long double>(p.mu)-left : 0,
                                        b==1 ? static_cast<long double>(right)-p.mu : 0);
      p.sigma = std::max(p.sigma, static_cast<double>(need));
      if ((a==1 && !std::isfinite(distributions::dfkml(left,p.mu,p.sigma,a,b,true))) ||
          (b==1 && !std::isfinite(distributions::dfkml(right,p.mu,p.sigma,a,b,true))))
        p.sigma = std::nextafter(p.sigma,INFINITY);
    }
    long double value = 0;
    for (double y : x) {
      const double ld = trial_log_density(y,p.mu,p.sigma,a,b);
      if (!std::isfinite(ld)) return;
      value += ld;
    }
    if (std::isfinite(static_cast<double>(value))) p.value = value;
  }

  // One local simplex per open face, with separate searches for every
  // lower dimensional boundary. No assumption of profile unimodality.
  Point solve(double a, double b, double tol) {
    std::array<int,4> axes{};
    int d = 0;
    if (a!=1) axes[d++]=0;
    if (b!=1) axes[d++]=1;
    if (std::isnan(a)) axes[d++]=2;
    if (std::isnan(b)) axes[d++]=3;
    const auto grid = [](double shape) {
      if (std::isnan(shape)) return std::vector<double>{-.75,0,.5,.9};
      return std::vector<double>{shape};
    };
    const double start = -std::log(static_cast<double>(x.size()-1));
    std::array<Point,5> v{};
    for (double i : grid(a)) for (double j : grid(b)) {
      Point p{{start,start,i,j}};
      evaluate(p);
      if (p.value>v[0].value) v[0]=p;
    }
    if (!d || !std::isfinite(v[0].value)) return v[0];
    for (int k=0;k<d;++k) {
      v[k+1]=v[0];
      const int axis=axes[k];
      v[k+1].z[axis] += axis<2 ? .7 : (v[0].z[axis]>.7 ? -.2 : .2);
      evaluate(v[k+1]);
    }
    while (!stopped) {
      for (int i=1;i<=d;++i)
        for (int j=i;j>0 && v[j].value>v[j-1].value;--j) std::swap(v[j],v[j-1]);
      double diameter=0;
      Point centre=v[0];
      for (int k=0;k<d;++k) {
        const int j=axes[k];
        centre.z[j]=0;
        for (int i=0;i<d;++i) {
          centre.z[j]+=v[i].z[j]/d;
          diameter=std::max(diameter,std::abs(v[i+1].z[j]-v[0].z[j]));
        }
      }
      // At an open face an infeasible vertex can be just one ulp
      // from the best feasible point. Further shrinkage can round back
      // to the same simplex. This returns only a numerical candidate.
      if (diameter<=tol && std::isfinite(v[0].value)) return v[0];
      const auto trial = [&](double factor) {
        Point p=centre;
        for (int k=0;k<d;++k) {
          const int j=axes[k];
          p.z[j]+=factor*(centre.z[j]-v[d].z[j]);
          if (j>=2 && std::abs(p.z[j])>=1) {
            p.value=-INFINITY;
            return p;
          }
        }
        evaluate(p);
        return p;
      };
      const Point r=trial(1);
      if (r.value>v[0].value) {
        const Point e=trial(2);
        v[d]=e.value>r.value ? e : r;
      } else if (r.value>v[d-1].value) {
        v[d]=r;
      } else {
        const Point c=trial(r.value>v[d].value ? .5 : -.5);
        if (c.value>std::max(r.value,v[d].value)) v[d]=c;
        else for (int i=1;i<=d;++i) {
          for (int k=0;k<d;++k) {
            const int j=axes[k];
            v[i].z[j]=(v[i].z[j]+v[0].z[j])/2;
          }
          evaluate(v[i]);
        }
      }
    }
    return {};
  }
};

// Error-free TwoSum check for exactly representable uniform support.
inline bool exact_sum(double x, double y, double expected) {
  const double sum=x+y;
  if (sum!=expected) return false;
  const double v=sum-x;
  return (x-(sum-v))+(y-v)==0;
}
}  // namespace fit_detail

// NaN denotes a free shape. tol controls local simplex diameter in the
// probability chart, never a coefficient certificate. maxit counts candidate
// likelihood evaluations across all strata, including invalid proposals.
inline FitResult search_free_affine(span x, double tol=1e-10, int maxit=5000,
                     double a=NAN, double b=NAN) {
  const auto s=classify_sample(x);
  if (s.kind==SampleCase::invalid || !(tol>0 && tol<1) || maxit<1 ||
      std::abs(a)>1 || std::abs(b)>1) return {FitStatus::invalid};
  const bool free_pair=std::isnan(a) && std::isnan(b);
  if (s.minimum==s.maximum || (free_pair && s.kind==SampleCase::unbounded))
    return {FitStatus::unbounded};
  const bool allows_uniform=(std::isnan(a) || a==1) && (std::isnan(b) || b==1);
  const bool uniform=(a==1 && b==1) || (allows_uniform && global_uniform::wins(x));
  if (!free_pair && !uniform && s.kind!=SampleCase::attained_subhalf) {
    Holds h;
    if (!std::isnan(a)) h.a=a;
    if (!std::isnan(b)) h.b=b;
    const auto kind=classify_holds(x,h).kind;
    if (kind==HoldCase::unbounded) return {FitStatus::unbounded};
    if (kind!=HoldCase::attained) return {FitStatus::unresolved};
  }
  if (free_pair && !uniform && s.kind==SampleCase::needs_comparison) return {FitStatus::unresolved};

  fit_detail::Search search{x,s.minimum,s.maximum,maxit};
  const auto faces=[](double shape) {
    if (std::isnan(shape)) return std::vector<double>{1,-1,NAN};
    return std::vector<double>{shape};
  };
  fit_detail::Point best;
  for (double i : faces(uniform ? 1 : a)) for (double j : faces(uniform ? 1 : b)) {
    auto p=search.solve(i,j,tol);
    if (search.stopped || !std::isfinite(p.value)) {
      FitResult error{search.stopped ? FitStatus::budget : FitStatus::failed};
      error.evaluations=search.used;
      return error;
    }
    if (search.used>=maxit) {
      FitResult error{FitStatus::budget};
      error.evaluations=search.used;
      return error;
    }
    ++search.used;
    long double replay=0;
    for (double y : x)
      replay+=distributions::dfkml(y,p.mu,p.sigma,p.z[2],p.z[3],true);
    p.value=static_cast<double>(replay);
    if (!std::isfinite(p.value)) return {FitStatus::failed};
    if (p.value>best.value) best=p;
  }
  if (!holds_detail::within(s.minimum,best.mu,best.sigma,best.z[2]) ||
      !holds_detail::within(-s.maximum,-best.mu,best.sigma,best.z[3])) {
    FitResult error{FitStatus::failed};
    error.evaluations=search.used;
    return error;
  }
  const bool exact=uniform && fit_detail::exact_sum(best.mu,-best.sigma,s.minimum)
                           && fit_detail::exact_sum(best.mu,best.sigma,s.maximum);
  if (exact) best.value=fit_detail::uniform_loglik(x.size(),best.sigma);
  return {exact ? FitStatus::exact_uniform : FitStatus::uncertified,
          best.mu,best.sigma,best.z[2],best.z[3],best.value,search.used};
}

}  // namespace fkml
}  // namespace cppunivariate
