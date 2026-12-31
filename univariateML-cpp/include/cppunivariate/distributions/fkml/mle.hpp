#pragma once

#include "../../core/maximizer_set.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"
#include "global_certificate.hpp"

namespace cppunivariate {

enum class FkmlStatus {
  Ok, InvalidArgument, InvalidInput, OutsideSupport, Unsupported, Unbounded,
  Unresolved, NumericalFailure, Budget
};

struct FkmlResult {
  double mu = NAN, sigma = NAN, a = NAN, b = NAN, logLik = NAN;
  int iterations = 0;
  FkmlStatus status = FkmlStatus::NumericalFailure;
  bool certified = false;
  MaximizerSet maximizers{};
  StopDetail stop_detail{};
};

inline FitOutcome outcome(const FkmlResult& r) {
  switch (r.status) {
    case FkmlStatus::Ok:
      if (!r.certified) return FitOutcome::undetermined();
      return FitOutcome::estimate(true, !r.maximizers.size);
    case FkmlStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case FkmlStatus::InvalidInput:
    case FkmlStatus::OutsideSupport: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case FkmlStatus::Unsupported: return FitOutcome::failure(OutcomeReason::Unsupported);
    case FkmlStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case FkmlStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case FkmlStatus::Budget: return FitOutcome::budget();
    case FkmlStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}

// NaN marks a free coordinate. Fully held inputs are density evaluations.
// Search, local inclusion and global comparison draw on one work budget.
inline FkmlResult fkml_mle(span x, double tol = 1e-10, int maxit = 2000,
                          double mu = NAN, double sigma = NAN, double a = NAN, double b = NAN) {
  FkmlResult r;
  if (!(tol > 0 && tol < 1) || maxit < 1 || std::isinf(mu) ||
      std::isinf(sigma) || sigma <= 0 || std::abs(a) > 1 || std::abs(b) > 1) {
    r.status = FkmlStatus::InvalidArgument;
    return r;
  }
  fkml::Holds h;
  if (!std::isnan(mu)) h.mu = mu;
  if (!std::isnan(sigma)) h.sigma = sigma;
  if (!std::isnan(a)) h.a = a;
  if (!std::isnan(b)) h.b = b;
  if (x.empty() || !std::all_of(x.begin(), x.end(), [](double y) { return std::isfinite(y); })) {
    r.status = FkmlStatus::InvalidInput;
    return r;
  }
  if (h.mu && h.sigma && h.a && h.b) {
    long double ll = 0;
    for (double y : x) {
      if (!fkml::holds_detail::within(y, mu, sigma, a) ||
          !fkml::holds_detail::within(-y, -mu, sigma, b)) {
        r.status = FkmlStatus::OutsideSupport;
        return r;
      }
      ll += distributions::dfkml(y, mu, sigma, a, b, true);
    }
    if (!std::isfinite(static_cast<double>(ll))) return r;
    return {mu, sigma, a, b, static_cast<double>(ll), 0, FkmlStatus::Ok, true};
  }
  if (x.size() > 10000) {
    r.status = FkmlStatus::Unsupported;
    return r;
  }
  const auto search = fkml::bounded_search(x, h, tol, static_cast<int>(certificate_budget(maxit)));
  const auto& f = search.fit;
  r.iterations = f.evaluations;
  switch (f.status) {
    case fkml::FitStatus::invalid: r.status = FkmlStatus::InvalidInput; return r;
    case fkml::FitStatus::infeasible: r.status = FkmlStatus::OutsideSupport; return r;
    case fkml::FitStatus::unbounded:
      r.status = FkmlStatus::Unbounded;
      r.logLik = r.stop_detail.loglik_lower = r.stop_detail.loglik_upper = INFINITY;
      return r;
    case fkml::FitStatus::unresolved: r.status = FkmlStatus::Unresolved; return r;
    case fkml::FitStatus::budget: {
      r.status = FkmlStatus::Budget;
      auto& stop = r.stop_detail;
      stop.budget_exhausted = true;
      stop.loglik_lower = search.comparison.lower;
      stop.loglik_upper = search.comparison.upper;
      if (std::isfinite(stop.loglik_lower)) {
        const auto& ll = search.local.representative;
        stop.candidates.push_back({{f.mu, f.sigma, f.a, f.b}, ll.l, ll.h});
      }
      return r;
    }
    case fkml::FitStatus::uncertified:
    case fkml::FitStatus::failed: return r;
    case fkml::FitStatus::uniform_interval: {
      Box box;
      box.axes[0] = interval(f.mu_lower, f.mu_upper, true, true);
      box.axes[0].range.lower_rounded = f.mu_lower_error != 0;
      box.axes[0].range.upper_rounded = f.mu_upper_error != 0;
      box.axes[1] = fixed(f.sigma);
      box.axes[2] = box.axes[3] = fixed(1);
      r.maximizers.dimension = 4;
      if (r.maximizers.add_box(box) != MaxsetStatus::Ok) return r;
      break;
    }
    case fkml::FitStatus::certified:
    case fkml::FitStatus::exact_uniform:
    case fkml::FitStatus::local: break;
  }
  r.mu = f.mu;
  r.sigma = f.sigma;
  r.a = f.a;
  r.b = f.b;
  r.logLik = f.loglik;
  r.status = FkmlStatus::Ok;
  r.certified = fkml::outcome(f).certified;
  return r;
}

}  // namespace cppunivariate
