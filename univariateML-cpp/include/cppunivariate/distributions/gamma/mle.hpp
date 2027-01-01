// Gamma MLE: Newton-Raphson on shape via the digamma equation
//   log(shape) - psi(shape) = log(mean(x)) - mean(log x)
// then rate = shape / mean(x). Initialization uses Minka's closed-form
// approximation (with a small empirical scaling; the golden samples are
// regression-only and the start carries no standing).
//
// Convergence is on the relative Newton step, |step| <= tol * shape, so
// newton_raphson_1d is the helper (see the comment at the call).
//
// Robust path. For nearly tied data s = log(mean) - mean(log x) is a
// difference of nearly equal numbers and shape is huge, where
// log(shape) - psi(shape) and the lgamma-based log-likelihood cancel
// catastrophically (shape went negative at data 1e8 + N(0, 1)). When s is
// small, or Newton leaves the domain or does not converge, s is recomputed
// from relative deviations, the root of log(k) - psi(k) = s is bisected in
// log(k) inside (1/(2s), 1/s) (Alzer 1997: 1/(2k) < log k - psi(k) < 1/k),
// with asymptotic series for large k, and the log-likelihood uses the
// Stirling form. Constant data have s = 0: no MLE (point-mass limit).
//
// Range. A sum that overflows is formed from data scaled by an exact power
// of two. A subnormal sample mean is rounded to a multiple of denorm_min, so
// s comes from relative deviations there too. When the scale mean/shape
// leaves the normal binary64 range it is formed by power-of-two scaling;
// below binary64 resolution the fit stops with TransformFailure and a
// tolerance detail, above the range with TransformFailure alone.

#pragma once
#include "../../core/libm.hpp"
#include "../../core/work_budget.hpp"
#include "cppunivariate/core/constants.hpp"
#include "../../core/precision.hpp"

#include "../../core/newton.hpp"
#include "../../core/reductions.hpp"
#include "../../core/span.hpp"
#include "../../core/outcome.hpp"
#include "../../core/stop_detail.hpp"
#include "../../special/special.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>

namespace cppunivariate {

enum class GammaStatus { Ok = 0, Degenerate, IterationFailure, InvalidInput, TransformFailure };

struct GammaResult {
  double shape;
  double scale;
  double logLik;
  int iterations;
  GammaStatus status = GammaStatus::Ok;
  StopDetail stop_detail{};
  bool evaluation_failure=false;
  double root_radius=NAN;
};

namespace gamma_detail {

// t - log1p(t) for t = x/c - 1 > -1, accurate near 0; ratio = x/c.
inline double phi(double t, double ratio) {
  if (std::abs(t) < 0.1) {
    double term = t * t, sum = 0.0;
    for (int j = 2; j < 60; ++j) {
      const double add = term / static_cast<double>(j);
      sum += (j % 2 == 0) ? add : -add;
      if (std::abs(add) <= 1e-17 * std::abs(sum)) break;
      term *= t;
    }
    return sum;
  }
  return t - std::log(ratio);
}

// log(k) - psi(k); asymptotic series for large k, where the direct
// difference cancels.
inline double log_minus_digamma(double k) {
  if (k >= 100.0) {
    const double r = 1.0 / k, r2 = r * r;
    return r * (0.5 + r * (1.0 / 12.0 - r2 * (1.0 / 120.0 - r2 * (1.0 / 252.0 - r2 / 240.0))));
  }
  return std::log(k) - cppunivariate::special::digamma(k);
}

// lgamma(k) - ((k - 1/2) log k - k + log(2 pi)/2) for k >= 100.
inline double stirlerr(double k) {
  const double r = 1.0 / k, r2 = r * r;
  return r * (1.0 / 12.0 - r2 * (1.0 / 360.0 - r2 * (1.0 / 1260.0 - r2 / 1680.0)));
}

// Practical relative radius around the returned shape. The score noise
// in G(k)-s is divided by |dG/dlog(k)|. The local slope is used at the
// upper endpoint, where its magnitude is smallest.
inline double shape_radius(double lo,double hi,double shape,double s_error) {
  constexpr double eps=std::numeric_limits<double>::epsilon();
  const double r=1/hi,r2=r*r;
  const double slope=hi>=100 ? r*(.5+r*(1./6-r2*(1./30-r2*(1./42-r2/30)))) :
      hi*special::trigamma(hi)-1;
  double score_error=3*eps*log_minus_digamma(lo);
  if(lo<100) {
    // One ulp for log, two for digamma and one rounding of the subtraction.
    const double direct_error=eps*(std::max(std::abs(std::log(lo)),std::abs(std::log(hi)))+
        2*std::max(std::abs(special::digamma(lo)),std::abs(special::digamma(hi)))+
        .5*log_minus_digamma(lo));
    score_error=std::max(score_error,direct_error);
  }
  const double bracket=std::max(std::abs(shape-lo),std::abs(hi-shape))/shape;
  return bracket+2*eps+(s_error+score_error)/slope;
}

// s = log(mean) - mean(log x) from deviations relative to c = mean.
inline double robust_s(span x, double mean_hat, double& error) {
  const double dn = static_cast<double>(x.size());
  double sum_d = 0.0, sum_phi = 0.0, sum_abs_d = 0.0;
  for (auto v : x) {
    const double ratio = v / mean_hat;
    const double t = (v - mean_hat) / mean_hat;
    sum_d += t;
    sum_abs_d += std::abs(t);
    sum_phi += phi(t, ratio);
  }
  const double m_d = sum_d / dn;
  const double mean_phi=sum_phi/dn, correction=phi(m_d,1+m_d);
  const double gap=mean_phi-correction;
  // The positive phi reduction costs about n*u. Reserve a per-term
  // allowance for relative deviations, phi and the mean correction.
  constexpr double eps=std::numeric_limits<double>::epsilon();
  error=eps*((12+dn/2)*(mean_phi+correction)+
      (3+dn/2)*sum_abs_d/dn*std::abs(m_d/(1+m_d))+std::abs(gap));
  return gap;
}
inline double robust_s(span x, double mean_hat) {
  double unused;
  return robust_s(x,mean_hat,unused);
}

// Scale and log likelihood when shape/mean_hat is not a normal binary64
// rate: a subnormal sample mean or a scale outside the normal range. The
// mean is c (1 + m), m the mean relative deviation from c = mean_hat, exact
// to rounding for any c; the log likelihood depends on the data only
// through s and mean(log x).
inline GammaResult finish(span x, double shape, double s, double lx_bar, double mean_hat,
                          double tol, int iterations) {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double dn = static_cast<double>(x.size());
  const double per_obs =
      shape >= 100.0
          ? 0.5 * std::log(shape) - 0.5 * std::log(2.0 * cppunivariate::pi) - stirlerr(shape) - shape * s - lx_bar
          : shape * std::log(shape) - shape - libm::lgamma(shape) - shape * s - lx_bar;
  const double logLik = dn * per_obs;
  if (!(shape > 0.0 && std::isfinite(shape)) || !std::isfinite(logLik) || !(mean_hat > 0.0 && std::isfinite(mean_hat)))
    return {nan, nan, nan, iterations, GammaStatus::IterationFailure};
  double m = 0.0;
  for (auto v : x) m += (v - mean_hat) / mean_hat;
  m /= dn;
  int e = 0;
  const double f = std::frexp(mean_hat, &e);  // mean_hat = f 2^e, f in [1/2, 1)
  const double mantissa = f * (1.0 + m) / shape;
  const double scale = std::ldexp(mantissa, e);
  if (std::isfinite(scale) && scale >= std::numeric_limits<double>::min()) return {shape, scale, logLik, iterations};
  GammaResult out{shape, nan, logLik, iterations, GammaStatus::TransformFailure};
  if (std::isfinite(scale)) {
    // Below the normal range the binary64 spacing is denorm_min: relative
    // resolution denorm_min/scale at the exact scale. (1, 2, 3)*denorm_min
    // has scale 0.372 denorm_min, which rounds to zero (TASK-214.3).
    const double log_scale = std::log(mantissa) + e * std::log(2.0);
    const double floor = libm::exp(std::log(std::numeric_limits<double>::denorm_min()) - log_scale);
    if (scale > 0.0 && floor <= std::min(tol, 1e-10)) return {shape, scale, logLik, iterations};
    out.stop_detail.accuracy_stop = AccuracyStop::Tolerance;
    out.stop_detail.attainable_tol = floor;
  }
  return out;
}

}  // namespace gamma_detail

inline GammaResult gamma_mle_impl(span x, double tol, int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n == 0 || !(tol>=0 && std::isfinite(tol)) || maxit<1) return {0.0, 0.0, kNaN, 0, GammaStatus::InvalidInput};

  for (double v : x) if (!(v > 0 && std::isfinite(v)))
    return {kNaN,kNaN,kNaN,0,GammaStatus::InvalidInput};

  const double dn = static_cast<double>(n);
  double mean_hat = cppunivariate::mean(x);
  if (!std::isfinite(mean_hat)) {
    // The sum overflows. Add the data scaled by 2^-k with 2^k >= 2n, which
    // keeps a double sum finite; in extended precision the scaling is exact
    // and the result equals the unscaled extended sum.
    int k = 0;
    std::frexp(dn, &k);
    ++k;
    CPPUNIV_EXTENDED_REAL total = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
    for (auto v : x) total += std::ldexp(static_cast<CPPUNIV_EXTENDED_REAL>(v), -k);
    mean_hat = std::ldexp(static_cast<double>(total / dn), k);
  }
  const double lx_bar = cppunivariate::mean_log(x);
  const double log_mean=std::log(mean_hat);
  double s = log_mean - lx_bar;

  bool all_equal = true;
  for (auto v : x) all_equal = all_equal && v == x[0];
  if (all_equal) return {kNaN, kNaN, kNaN, 0, GammaStatus::Degenerate};
  if (!(tol>0)) return {kNaN,kNaN,kNaN,0,GammaStatus::InvalidInput};

  int iterations = 0;
  constexpr double eps=std::numeric_limits<double>::epsilon();
  double s_error=eps*((2+dn/2)*(1+std::abs(log_mean)+std::abs(lx_bar))+std::abs(s));
  // The direct s needs a mean with full relative accuracy; a subnormal mean
  // is rounded to a multiple of denorm_min.
  if (s >= 1e-3 && std::isfinite(s) && mean_hat >= std::numeric_limits<double>::min()) {
    auto f_over_df = [s](double shape) {
      return (std::log(shape) - cppunivariate::special::digamma(shape) - s) /
             (1.0 / shape - cppunivariate::special::trigamma(shape));
    };
    const double init = 1.0 / (12.0 * s) *
                            (3.0 - s + std::sqrt((s - 3.0) * (s - 3.0) + 24.0 * s)) *
                            0.9989 +
                        0.0102;
    // Stop when the Newton step is at most tol * shape and apply it
    // (`newton_raphson_1d`, relative step). The score log k - psi(k) - s is
    // strictly decreasing and convex in k, so the Newton step is an estimate
    // of the error k - k* that is exact to first order: after the step the
    // error is O(step^2), far below tol * k. The shape is positive, so a
    // relative rule is the contract's tol * |k*|; the scale is the closed form
    // shape / mean and inherits it.
    auto nr = cppunivariate::newton_raphson_1d(init, f_over_df, tol, maxit);
    if (nr.converged && nr.x > 0.0 && std::isfinite(nr.x)) {
      const double rate = nr.x / mean_hat;
      const double logLik = dn * (nr.x * std::log(rate) - libm::lgamma(nr.x) +
                                  (nr.x - 1.0) * lx_bar - rate * mean_hat);
      if (std::isfinite(logLik) && rate >= std::numeric_limits<double>::min() &&
          rate <= 1.0 / std::numeric_limits<double>::min())
        return {nr.x, 1.0 / rate, logLik, nr.iterations};
      return gamma_detail::finish(x, nr.x, s, lx_bar, mean_hat, tol, nr.iterations);
    }
    iterations = nr.iterations;
  } else {
    s = gamma_detail::robust_s(x, mean_hat, s_error);
  }
  if (!(s > 0.0) || !std::isfinite(s)) {
    return {kNaN, kNaN, kNaN, iterations, GammaStatus::IterationFailure};
  }

  double lo = 0.25 / s, hi = 2.0 / s;
  for (int i = 0; i < maxit && hi / lo - 1.0 > 4.0 * std::numeric_limits<double>::epsilon(); ++i) {
    const double mid = std::sqrt(lo) * std::sqrt(hi);
    if (gamma_detail::log_minus_digamma(mid) > s) lo = mid; else hi = mid;
    ++iterations;
  }
  if (hi / lo - 1.0 > 4.0 * std::numeric_limits<double>::epsilon())
    return {kNaN, kNaN, kNaN, iterations, GammaStatus::IterationFailure};
  const double shape = std::sqrt(lo) * std::sqrt(hi);
  const double rate = shape / mean_hat;
  // Per observation: k log k - k - lgamma(k) - k s - mean(log x).
  const double per_obs =
      shape >= 100.0
          ? 0.5 * std::log(shape) - 0.5 * std::log(2.0 * cppunivariate::pi) -
                gamma_detail::stirlerr(shape) - shape * s - lx_bar
          : shape * std::log(shape) - shape - libm::lgamma(shape) - shape * s - lx_bar;
  const double logLik = dn * per_obs;
  if (!std::isfinite(shape) || !std::isfinite(logLik)) {
    return {kNaN, kNaN, kNaN, iterations, GammaStatus::IterationFailure};
  }
  const bool normal_rate=mean_hat>=std::numeric_limits<double>::min() &&
      rate>=std::numeric_limits<double>::min() && rate<=1.0/std::numeric_limits<double>::min();
  auto result=normal_rate ? GammaResult{shape,1.0/rate,logLik,iterations} :
      gamma_detail::finish(x,shape,s,lx_bar,mean_hat,tol,iterations);
  result.root_radius=gamma_detail::shape_radius(lo,hi,shape,s_error);
  return result;
}

// A fixed rate (1/scale) gives a strictly decreasing digamma score; a fixed
// shape gives the rate analytically. NaN denotes a free coefficient. `rate`
// is computed internally (1/scale) for the digamma equation and the
// log-likelihood; a held scale is returned verbatim, never round-tripped.
inline GammaResult gamma_mle_impl(span x, double tol, int maxit, double shape, double scale) {
  maxit = static_cast<int>(solver_budget(maxit));
  if (std::isnan(shape) && std::isnan(scale)) return gamma_mle_impl(x,tol,maxit);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  if (x.size()==0 || !(tol>0 && std::isfinite(tol)) || maxit<=0 || (!std::isnan(shape) && !(shape>0 && std::isfinite(shape))) ||
      (!std::isnan(scale) && !(scale>0 && std::isfinite(scale))))
    return {nan,nan,nan,0,GammaStatus::InvalidInput};
  CPPUNIV_EXTENDED_REAL total=0,logs=0;
  for(double v:x) {
    if (!(v>0 && std::isfinite(v))) return {nan,nan,nan,0,GammaStatus::InvalidInput};
    total+=v; logs+=std::log(v);
  }
  const double n=static_cast<double>(x.size());
  int iterations=0;
  double rate;
  if (std::isnan(scale) && !std::isfinite(total)) {
    double mean=0; for(double v:x) mean+=v/n;
    scale=mean/shape; rate=1/scale;
    double penalty=0; for(double v:x) penalty+=v/scale;
    const double ll=n*(shape*std::log(rate)-libm::lgamma(shape))+(shape-1)*static_cast<double>(logs)-penalty;
    return {shape,scale,ll,0,std::isfinite(ll)?GammaStatus::Ok:GammaStatus::IterationFailure};
  }
  if (std::isnan(scale)) {
    rate=static_cast<double>(static_cast<CPPUNIV_EXTENDED_REAL>(shape)*n/total);
    scale=1.0/rate;
  } else {
    rate=1.0/scale;
  }
  if (std::isnan(shape)) {
    const double target=std::log(rate)+static_cast<double>(logs/n);
    double lo=-745,hi=710;
    for (int j=0;j<maxit && hi-lo>1e-12;++j) {
      const double mid=(lo+hi)/2;
      if (cppunivariate::special::digamma(libm::exp(mid))<target) lo=mid; else hi=mid;
      ++iterations;
    }
    if(hi-lo>1e-12)return {nan,scale,nan,iterations,GammaStatus::IterationFailure};
    shape=libm::exp((lo+hi)/2);
  }
  const double ll=static_cast<double>(n*(shape*std::log(rate)-libm::lgamma(shape))+(shape-1)*logs-rate*total);
  return {shape,scale,ll,iterations,std::isfinite(ll)?GammaStatus::Ok:GammaStatus::IterationFailure};
}

// The profile objective assumes an exact mean/shape scale. Rounding that scale
// can matter for concentrated samples; report the likelihood of the returned law.
inline GammaResult gamma_mle(span x, double tol, int maxit, double shape, double scale) {
  auto r=gamma_mle_impl(x,tol,maxit,shape,scale);
  if(r.status==GammaStatus::Ok) {
    double ll=0;
    for(double v:x) ll+=special::gamma_log_density_positive(v,r.shape,r.scale);
    r.logLik=ll;
    if(!std::isfinite(ll))r.status=GammaStatus::IterationFailure;
    if(!(r.shape>0 && std::isfinite(r.shape) && r.scale>0 && std::isfinite(r.scale)))r.status=GammaStatus::TransformFailure;
  }
  if(r.status==GammaStatus::IterationFailure && r.shape>0 && std::isfinite(r.shape) &&
     r.scale>0 && std::isfinite(r.scale) && !std::isfinite(r.logLik))r.evaluation_failure=true;
  return r;
}
inline GammaResult gamma_mle(span x, double tol, int maxit) {
  return gamma_mle(x,tol,maxit,NAN,NAN);
}

// TransformFailure: the data or the scale estimate exceed binary64; with a
// tolerance detail, the scale lies below binary64 resolution.
inline FitOutcome outcome(const GammaResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  switch (r.status) {
    case GammaStatus::Ok: return FitOutcome::singleton(true);
    case GammaStatus::Degenerate: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case GammaStatus::IterationFailure: return FitOutcome::failure(r.evaluation_failure?OutcomeReason::Evaluation:OutcomeReason::NoConvergence);
    case GammaStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case GammaStatus::TransformFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}

}  // namespace cppunivariate
