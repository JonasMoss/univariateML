#pragma once

#include "../../core/maximizer_set.hpp"
#include "../../core/outcome.hpp"
#include "../../core/stop_detail.hpp"
#include <cmath>

namespace cppunivariate {

enum class QgaussStatus {
  Ok, InvalidInput, InvalidArgument, OutsideSupport, SingularEndpoint,
  Unbounded, ScaleBoundary, IterationFailure, NumericalFailure, Unresolved, Budget
};

struct QgaussResult {
  double mu = NAN, sigma = NAN, eta = NAN, logLik = NAN;
  int iterations = 0;
  QgaussStatus status = QgaussStatus::NumericalFailure;
  unsigned restricted = 0;
  bool certified = true;
  bool singleton_proved = true;
  MaximizerSet maximizers{};
  StopDetail stop_detail{};
};

inline FitOutcome outcome(const QgaussResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance)
    return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning)
    return FitOutcome::failure(OutcomeReason::Conditioning);
  switch (r.status) {
    case QgaussStatus::Ok:
      if (r.maximizers.size) return FitOutcome::estimate(r.certified, false);
      if (!r.singleton_proved) return FitOutcome::unknown_cardinality(r.certified);
      return FitOutcome::singleton(r.certified);
    case QgaussStatus::InvalidInput:
    case QgaussStatus::OutsideSupport: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case QgaussStatus::InvalidArgument: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case QgaussStatus::SingularEndpoint:
    case QgaussStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case QgaussStatus::ScaleBoundary: return FitOutcome::nonexistence(OutcomeReason::Unattained);
    case QgaussStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
    case QgaussStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case QgaussStatus::Unresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case QgaussStatus::Budget: return FitOutcome::budget();
  }
  return {};
}

}  // namespace cppunivariate
