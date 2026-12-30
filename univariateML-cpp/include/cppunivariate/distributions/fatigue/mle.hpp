// Birnbaum-Saunders (Fatigue Life) MLE.
//
// Complete rational-score inclusion in beta; alpha profiles analytically.

#pragma once
#include "../../core/maximizer_set.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/precision.hpp"

#include "../../core/newton.hpp"
#include "../../core/span.hpp"
#include "../../special/special.hpp"

#include <cmath>
#include <algorithm>
#include <vector>
#include <cstddef>
#include <limits>

namespace cppunivariate {

enum class FatigueStatus { Ok, InvalidInput, Unbounded, SearchFailure, Unsupported };

struct FatigueResult {
  double alpha;
  double beta;
  double logLik;
  int iterations;
  FatigueStatus status = FatigueStatus::Ok;
  StopDetail stop_detail{};
  bool transformation_failure=false;
  bool certified=true;
  bool proved_tie=false;
  MaximizerSet maximizers{}; bool singleton_proved = false;
};

// Comparison candidates are (alpha, beta); the adapter appends the held mu.
inline bool family_point(const FatigueResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 2 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && c.coef[0] > 0 && c.coef[1] > 0;
}
// A comparison tie lists every converged score root (bisection to 0.01*tol in
// beta, alpha resolved alongside), evaluated by the same value() as the Ok
// result, which is the best of these roots; the constant-sample pair is the
// closed-form pair of roots.
inline bool accurate_point(const FatigueResult& r, const FitCandidate& c) {
  return family_point(r, c) && point_value(c);
}

inline FitOutcome outcome(const FatigueResult& r) {
  if(r.transformation_failure)return FitOutcome::failure(OutcomeReason::Evaluation);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.status == FatigueStatus::SearchFailure && r.stop_detail.budget_exhausted) return FitOutcome::budget();
  if (r.status == FatigueStatus::SearchFailure && r.stop_detail.comparison_tie) {
    if (r.maximizers.size) return FitOutcome::estimate(true, false);
    const auto selected = comparison_outcome_of(r);
    return selected.kind == OutcomeKind::Estimate ? FitOutcome::undetermined() : selected;
  }
  switch (r.status) {
    case FatigueStatus::Unsupported: return FitOutcome::failure(OutcomeReason::Unsupported);
    case FatigueStatus::Ok: return r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified);
    case FatigueStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case FatigueStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case FatigueStatus::SearchFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
  }
  return {};
}

#include "certificate.hpp"

// Optional Newton proposal. The public fit returns the complete rational
// inclusion root, with both coefficient widths checked.
inline FatigueResult fatigue_proposal_impl(span x, double tol, int maxit, bool standardized) {
  maxit = static_cast<int>(solver_budget(maxit));
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n == 0) return {0.0, 0.0, kNaN, 0, FatigueStatus::InvalidInput};

  bool constant = true;
  double unit = 0.0;
  for (auto v : x) { constant = constant && v == x[0]; unit = std::max(unit,v); }
  if (constant) return {kNaN,kNaN,kNaN,0,FatigueStatus::Unbounded};
  if (unit > 0.0 && std::isfinite(unit) && !standardized) {
    std::vector<double> y(n);
    for (std::size_t i=0;i<n;++i) {
      y[i]=x[i]/unit;
      if (!(y[i]>0.0)) return {kNaN,kNaN,kNaN,0};
    }
    const auto r=fatigue_proposal_impl(span{y.data(),n},tol,maxit,true);
    return {r.alpha,r.beta*unit,r.logLik-static_cast<double>(n)*std::log(unit),r.iterations,r.status};
  }

  const double dn = static_cast<double>(n);
  double sum_x = 0.0, sum_sqrt_x = 0.0, sum_inv_sqrt_x = 0.0;
  CPPUNIV_EXTENDED_REAL sum_inv_x = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
  for (auto v : x) {
    sum_x += v;
    sum_inv_x += CPPUNIV_EXTENDED_LITERAL(1.0,1.0L) / v;
    const double sx = std::sqrt(v);
    sum_sqrt_x += sx;
    sum_inv_sqrt_x += 1.0 / sx;
  }
  const double x_bar = sum_x / dn;
  const double x_inv_bar = dn / sum_inv_x;

  auto f_over_df = [&](double beta) {
    CPPUNIV_EXTENDED_REAL sum_xb = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L), sum_xb_sq = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
    for (auto v : x) {
      const CPPUNIV_EXTENDED_REAL xb = CPPUNIV_EXTENDED_LITERAL(1.0,1.0L) / (static_cast<CPPUNIV_EXTENDED_REAL>(v) + beta);
      sum_xb += xb;
      sum_xb_sq += xb * xb;
    }
    const CPPUNIV_EXTENDED_REAL xi = dn / sum_xb;
    const CPPUNIV_EXTENDED_REAL dxi = sum_xb_sq * xi * xi / dn;
    const CPPUNIV_EXTENDED_REAL f =
        static_cast<CPPUNIV_EXTENDED_REAL>(beta) * beta - beta * (2.0 * x_inv_bar + xi) + x_inv_bar * (x_bar + xi);
    const CPPUNIV_EXTENDED_REAL df =
        2.0 * beta - (2.0 * x_inv_bar + xi) - beta * dxi + x_inv_bar * dxi;
    return static_cast<double>(f / df);
  };

  // Method-of-moments start.
  const double beta0 = sum_sqrt_x / sum_inv_sqrt_x;
  auto nr = cppunivariate::newton_raphson_1d(beta0, f_over_df, tol, maxit);
  double beta = nr.x;
  if (!(beta>0.0) || !std::isfinite(beta) || !nr.converged) {
    // The profile root lies between harmonic and arithmetic means.
    double lo=x_inv_bar, hi=x_bar;
    for (int j=0;j<maxit;++j) {
      const double mid=std::sqrt(lo)*std::sqrt(hi);
      CPPUNIV_EXTENDED_REAL inv=CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
      for (auto v:x) inv+=CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)/(static_cast<CPPUNIV_EXTENDED_REAL>(v)+mid);
      const CPPUNIV_EXTENDED_REAL xi=dn/inv;
      const CPPUNIV_EXTENDED_REAL f=static_cast<CPPUNIV_EXTENDED_REAL>(mid)*mid-mid*(2.0*x_inv_bar+xi)+x_inv_bar*(x_bar+xi);
      if (f>0.0) lo=mid; else hi=mid;
    }
    if (hi-lo > 1e-12*hi)
      return {kNaN,kNaN,kNaN,nr.iterations,FatigueStatus::SearchFailure};
    beta=std::sqrt(lo)*std::sqrt(hi);
  }
  // Standard Birnbaum-Saunders α-MLE FOC: α² = x̄/β + β/H(x) − 2, where
  // H(x) = n/Σ(1/x_i) is the harmonic mean. The −2 was missing in the
  // historical R code this was ported from; the bug shipped silently
  // for years because the goldens and existing tests were generated by
  // (and self-consistent against) the buggy fitter. The AI-first
  // validation harness flagged it on 2026-05-10 by symbolically
  // deriving the score from the standard BS density and finding it
  // ≈ 30 at the recovered α — see roadmap/2026-05-10-fatigue-cost-mismatch.md
  // for the full investigation.
  CPPUNIV_EXTENDED_REAL alpha_sq=CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
  for (auto v:x) {
    const CPPUNIV_EXTENDED_REAL d=(static_cast<CPPUNIV_EXTENDED_REAL>(v)-beta)/std::sqrt(static_cast<CPPUNIV_EXTENDED_REAL>(v))/std::sqrt(static_cast<CPPUNIV_EXTENDED_REAL>(beta));
    alpha_sq+=d*d;
  }
  const double alpha=static_cast<double>(std::sqrt(alpha_sq/dn));

  double logLik = 0.0;
  for (auto v : x) {
    const double sx = std::sqrt(v) / std::sqrt(beta);
    const double sy = std::sqrt(beta) / std::sqrt(v);
    const double z = static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(v)-beta)/std::sqrt(static_cast<CPPUNIV_EXTENDED_REAL>(v))/std::sqrt(static_cast<CPPUNIV_EXTENDED_REAL>(beta))/alpha);
    const double log_pref = std::log(sx + sy) - std::log(2.0 * alpha) - std::log(v);
    const double log_phi = cppunivariate::special::dnorm(z, 0.0, 1.0, 1);
    logLik += log_pref + log_phi;
  }
  return {alpha, beta, logLik, nr.iterations};
}

inline void fatigue_reciprocal_set(FatigueResult& result, double alpha, double mu,
                                    double tol, std::uint8_t dimension) {
  result.maximizers = {};
  if (result.proved_tie) {
    // For a constant shifted observation y and held alpha > 2 the
    // density is proportional to w*exp(-w*w/(2*alpha*alpha)),
    // where w = sqrt(beta/y) + sqrt(y/beta). Its unique optimal
    // w = alpha has exactly two inverse branches.
    std::array<Point, 2> points;
    const auto& candidates = result.stop_detail.candidates;
    constexpr double margin = 12*std::numeric_limits<double>::epsilon();
    bool accurate = candidates.size() == points.size();
    for (std::size_t i=0; accurate && i<points.size(); ++i) {
      const double b = candidates[i].coef[1];
      const double lower = std::nextafter(b*(1-margin),0.);
      const double upper = std::nextafter(b*(1+margin),INFINITY);
      accurate = lower > 0 && std::isfinite(upper) &&
          std::max(b-lower,upper-b) <= tol*b;
      points[i] = Point{{{alpha,b,mu}}, Enclosure{{{alpha,lower,mu}},{{alpha,upper,mu}}}};
    }
    result.maximizers.dimension = dimension;
    result.maximizers.arbitrary_choice = true;
    if (!accurate || result.maximizers.add_points({points.data(),points.size()}) != MaxsetStatus::Ok)
      result.proved_tie = false;
  }
}

// With beta held, alpha has its exact RMS solution. With alpha held,
// certify every beta-profile maximum (the profile can be multimodal).
inline FatigueResult fatigue_mle(span x, double tol, int maxit,
    double held_alpha = std::numeric_limits<double>::quiet_NaN(),
    double held_beta = std::numeric_limits<double>::quiet_NaN()) {
  maxit = static_cast<int>(solver_budget(maxit));
  const bool fa=!std::isnan(held_alpha), fb=!std::isnan(held_beta);
  if (!fa && !fb) {
    auto certified=fatigue_certificate::fit(x,tol,maxit,held_alpha,held_beta);
    if(certified.status!=FatigueStatus::Ok)return certified;
    return certified;
  }
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if (x.empty() || !(tol>0) || !std::isfinite(tol) || maxit<=0 ||
      (fa && (!(held_alpha>0)||!std::isfinite(held_alpha))) ||
      (fb && (!(held_beta>0)||!std::isfinite(held_beta)))) return {nan,nan,nan,0,FatigueStatus::InvalidInput};
  auto result = fatigue_certificate::fit(x,tol,maxit,held_alpha,held_beta);
  fatigue_reciprocal_set(result, held_alpha, 0, tol, 2);
  return result;
}

}  // namespace cppunivariate

namespace cppunivariate {
// Held threshold translation has unit Jacobian. Preserve delegate statuses.
inline FatigueResult fatigue_mle_shifted(span x, double mu, double tol, int maxit,
    double alpha=std::numeric_limits<double>::quiet_NaN(),
    double beta=std::numeric_limits<double>::quiet_NaN()) {
  maxit = static_cast<int>(solver_budget(maxit));
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const auto transform_failure=[&]() {
    FatigueResult out{nan,nan,nan,0,FatigueStatus::SearchFailure};
    out.transformation_failure=true;return out;
  };
  const bool free_mu=std::isnan(mu);
  if((!free_mu && !std::isfinite(mu)) || x.empty() || !(tol>0 && std::isfinite(tol)) || maxit<1 ||
     (!std::isnan(alpha) && !(alpha>0 && std::isfinite(alpha))) ||
     (!std::isnan(beta) && !(beta>0 && std::isfinite(beta))))
    return {nan,nan,nan,0,FatigueStatus::InvalidInput};
  bool constant=true;
  for(double v:x) {
    if(!std::isfinite(v) || (!free_mu && !(v>mu)))return {nan,nan,nan,0,FatigueStatus::InvalidInput};
    constant=constant && v==x[0];
  }
  if(free_mu) {
    // The joint collapse in the dossier diverges at every minimum, including ties.
    if(std::isnan(alpha) && std::isnan(beta))return {nan,nan,INFINITY,0,FatigueStatus::Unbounded};
    return {nan,nan,nan,0,FatigueStatus::Unsupported};
  }
  if(constant && std::isnan(alpha) && std::isnan(beta))return {nan,nan,nan,0,FatigueStatus::Unbounded};
  std::vector<double> shifted(x.size());
  for(std::size_t i=0;i<x.size();++i) {
    shifted[i]=x[i]-mu;
    if(!std::isfinite(shifted[i]))return transform_failure();
  }
  auto result=fatigue_mle(span{shifted.data(),shifted.size()},tol,maxit,alpha,beta);
  if (!constant) result.proved_tie = false;
  if(result.status==FatigueStatus::Unbounded) {
    bool distinct=false,rounded=false;
    for(std::size_t i=0;i<x.size();++i) {
      distinct=distinct||x[i]!=x[0];
      if(!std::isnan(beta)) {
        // TwoDiff residual: x[i]-mu = shifted[i]+error exactly when its
        // intermediates are representable. A rounded zero RMS is not a
        // mathematical collapse at the supplied beta.
        const double virtual_mu=x[i]-shifted[i];
        const double error=(x[i]-(shifted[i]+virtual_mu))+(virtual_mu-mu);
        rounded=rounded||error!=0;
      }
    }
    if(distinct||rounded)return transform_failure();
  }
  if (constant && result.maximizers.size)
    fatigue_reciprocal_set(result, alpha, mu, tol, 3);
  else result.maximizers = {};
  return result;
}
} // namespace cppunivariate
