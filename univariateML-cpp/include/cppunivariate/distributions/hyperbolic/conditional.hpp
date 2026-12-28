// Internal conditional likelihood solves. See the dossier for the supported
// holds. No general-purpose fitter is registered at the probability stage.
#pragma once
#include "dpqr.hpp"
#include "roots.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"

namespace cppunivariate {

enum class HyperbolicStatus {
  Ok, InvalidInput, InvalidArgument, Unbounded, Unsupported,
  IterationFailure, NumericalFailure
};

struct HyperbolicResult {
  double alpha = NAN, beta = NAN, delta = NAN, mu = NAN, logLik = NAN;
  int iterations = 0;
  HyperbolicStatus status = HyperbolicStatus::NumericalFailure;
  StopDetail stop_detail;
};

inline FitOutcome outcome(const HyperbolicResult& r) {
  switch (r.status) {
    case HyperbolicStatus::Ok: return FitOutcome::singleton(true);
    case HyperbolicStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case HyperbolicStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case HyperbolicStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case HyperbolicStatus::Unsupported: return FitOutcome::failure(OutcomeReason::Unsupported);
    case HyperbolicStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case HyperbolicStatus::NumericalFailure:
      if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance)
        return FitOutcome::failure(OutcomeReason::Tolerance);
      if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning)
        return FitOutcome::failure(OutcomeReason::Conditioning);
      return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return FitOutcome::failure(OutcomeReason::Evaluation);
}

namespace hyperbolic_fit_detail {

// NaN denotes a free parameter. Only the cases proved in the likelihood
// note are solved here. In particular a joint all-free estimate is absent.
inline HyperbolicResult conditional_fit(span x, double alpha, double beta,
                                       double delta, double mu,
                                       double tol = 1e-10, int maxit = 200) {
  HyperbolicResult r;
  const auto fail = [&](HyperbolicStatus s) { r.status = s; return r; };
  if (x.empty()) return fail(HyperbolicStatus::InvalidInput);
  bool constant = true;
  for (double xi : x) {
    if (!std::isfinite(xi)) return fail(HyperbolicStatus::InvalidInput);
    if (xi != x[0]) constant = false;
  }
  const bool fa = std::isnan(alpha), fb = std::isnan(beta);
  const bool fd = std::isnan(delta), fm = std::isnan(mu);
  const bool fitting = fa || fb || fd || fm;
  if (std::isinf(alpha) || std::isinf(beta) || std::isinf(delta) || std::isinf(mu) ||
      (!fa && !(alpha > (fb ? 0 : std::abs(beta)))) || (!fd && !(delta > 0)) ||
      (fitting && (!(tol > 0) || !std::isfinite(tol) || maxit <= 0)))
    return fail(HyperbolicStatus::InvalidArgument);

  // Increasing alpha concentrates the density at the observation.
  // If only beta can align the mode, hold its ratio to alpha fixed.
  if (constant && fa && (fb || fm || mu == x[0]))
    return fail(HyperbolicStatus::Unbounded);
  if (fd || (fm && (fb || (fa && beta != 0))))
    return fail(HyperbolicStatus::Unsupported);

  const int cap = static_cast<int>(solver_budget(maxit));
  const auto breakdown = [&]() {
    return fail(r.iterations >= cap ? HyperbolicStatus::IterationFailure
                                    : HyperbolicStatus::NumericalFailure);
  };
  // Preserve sub-ulp displacements for the subsequent symmetric shape
  // equation, even if the original sample is far from the origin.
  const ExtendedReal pivot = fm && fa ? x[0] : 0;
  ExtendedReal a = alpha, b = beta, m = mu;
  if (fm) {
    m = location(x,fa ? 1 : a,b,delta,tol,cap,r.iterations,pivot);
    if (!std::isfinite(m)) return breakdown();
  }
  if (fa || fb) {
    const auto v = moments(x,m,delta,pivot);
    if (fa && fb) {
      a = both_shapes(v,delta,tol,cap,r.iterations);
      b = a*(v.y/(v.radius+1/a));
    } else if (fa) {
      a = alpha_only(v,b,delta,tol,cap,r.iterations);
    } else {
      b = beta_only(v,a,delta,tol,cap,r.iterations);
    }
    if (!std::isfinite(a) || !std::isfinite(b)) return breakdown();
  }

  r.alpha = static_cast<double>(a);
  r.beta = static_cast<double>(b);
  r.delta = delta;
  r.mu = static_cast<double>(pivot+m);
  if (!std::isfinite(r.alpha) || !(r.alpha > std::abs(r.beta)) ||
      !std::isfinite(r.mu)) return fail(HyperbolicStatus::NumericalFailure);
  Sum likelihood;
  for (double xi : x) {
    likelihood.add(distributions::dhyperbolic(xi,r.alpha,r.beta,delta,r.mu,true));
  }
  r.logLik = static_cast<double>(likelihood.value());
  if (!std::isfinite(r.logLik)) return fail(HyperbolicStatus::NumericalFailure);

  if (fitting) {
    // Allow for the Bessel ratio and conversion from the solve chart.
    // The sign checks use this same minimum resolution.
    r.stop_detail.accuracy_stop = AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol = 1e-13;
    record_accuracy(r,tol,{r.alpha,r.beta,delta,r.mu},
                    {fa ? r.alpha : 0,fb ? r.alpha : 0,0,
                     fm ? std::max(delta,std::abs(r.mu)) : 0});
    if (r.stop_detail.accuracy_stop != AccuracyStop::None)
      return fail(HyperbolicStatus::NumericalFailure);
  }
  r.status = HyperbolicStatus::Ok;
  return r;
}

}  // namespace hyperbolic_fit_detail
}  // namespace cppunivariate
