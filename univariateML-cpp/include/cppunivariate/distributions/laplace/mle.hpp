// Laplace MLE: midpoint of the median interval for location, mean absolute deviation for scale.

#pragma once
#include "../../core/maximizer_set.hpp"
#include "../../core/precision.hpp"

#include "../../core/span.hpp"
#include "../../core/outcome.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
#include <vector>

namespace cppunivariate {

enum class LaplaceStatus { Ok, InvalidInput, Unbounded, IterationFailure };

struct LaplaceResult {
  double mu;
  double sigma;
  double logLik;
  LaplaceStatus status = LaplaceStatus::Ok;
  bool unique = true;
  MaximizerSet maximizers{};
};

// The absolute-deviation sum is minimized exactly on the median interval.
// Its constant value there also gives the same profiled scale at every median.
inline LaplaceResult laplace_with_median_set(LaplaceResult result, double lower, double upper,
                                           bool held_scale) {
  if (result.status == LaplaceStatus::Ok && !result.unique) {
    Box piece;
    piece.axes = {interval(lower, upper, true, true), fixed(result.sigma)};
    piece.axes[1].range.lower_rounded = piece.axes[1].range.upper_rounded = !held_scale;
    result.maximizers.dimension = 2;
    result.maximizers.add_box(piece);
  }
  return result;
}

inline LaplaceResult laplace_mle(span x) {
  const std::size_t n = x.size();
  if (n == 0) {
    constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
    return {kNaN, kNaN, kNaN, LaplaceStatus::InvalidInput};
  }
  for (double v : x) if (!std::isfinite(v)) return {NAN,NAN,NAN,LaplaceStatus::InvalidInput};
  std::vector<double> sorted(x.begin(), x.end());
  std::sort(sorted.begin(), sorted.end());
  const double lower = sorted[(n - 1) / 2], upper = sorted[n / 2];
  const double mu = interval_midpoint(lower, upper);
  double abs_sum = 0.0;
  for (auto v : x) abs_sum += std::abs(v - mu);
  const double sigma = abs_sum / static_cast<double>(n);
  const double logLik =
      -static_cast<double>(n) * (std::log(2.0) + std::log(sigma)) - abs_sum / sigma;
  return laplace_with_median_set({mu, sigma, logLik, abs_sum==0 ? LaplaceStatus::Unbounded : std::isfinite(mu) && std::isfinite(sigma) && std::isfinite(logLik) ? LaplaceStatus::Ok : LaplaceStatus::IterationFailure,
          lower == upper}, lower, upper, false);
}


inline LaplaceResult laplace_mle(span x,double mu,double sigma) {
  if(std::isnan(mu)&&std::isnan(sigma))return laplace_mle(x);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if(x.empty())return {nan,nan,nan,LaplaceStatus::InvalidInput};
  if ((!std::isnan(mu) && !std::isfinite(mu)) ||
      (!std::isnan(sigma) && !(sigma > 0 && std::isfinite(sigma))))
    return {nan,nan,nan,LaplaceStatus::InvalidInput};
  for (double v : x) if (!std::isfinite(v)) return {NAN,NAN,NAN,LaplaceStatus::InvalidInput};
  std::vector<double> y(x.begin(),x.end());std::sort(y.begin(),y.end());
  const double m=std::isnan(mu)?interval_midpoint(y[(y.size()-1)/2],y[y.size()/2]):mu;
  CPPUNIV_EXTENDED_REAL a=0;for(double v:x)a+=std::abs(static_cast<CPPUNIV_EXTENDED_REAL>(v)-m);
  const double s=std::isnan(sigma)?static_cast<double>(a/x.size()):sigma;
  const double ll=-static_cast<double>(x.size())*(std::log(2.0)+std::log(s))-static_cast<double>(a/s);
  return laplace_with_median_set({m,s,ll,std::isnan(sigma) && a==0 ? LaplaceStatus::Unbounded : std::isfinite(m) && std::isfinite(s) && std::isfinite(ll) ? LaplaceStatus::Ok : LaplaceStatus::IterationFailure,
          !std::isnan(mu) || y[(y.size()-1)/2]==y[y.size()/2]}, y[(y.size()-1)/2], y[y.size()/2], !std::isnan(sigma));
}

// Every point of the median interval maximizes the likelihood; `unique` says
// whether that interval is a single point.
inline FitOutcome outcome(const LaplaceResult& r) {
  switch (r.status) {
    case LaplaceStatus::Ok: return FitOutcome::estimate(true, r.unique);
    case LaplaceStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case LaplaceStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case LaplaceStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}

}  // namespace cppunivariate
