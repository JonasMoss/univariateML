#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/bbinom/mle.hpp"
#include <cmath>
#include <limits>
#include <string>
namespace umvl_binding {
inline FitResult fit_bbinom(cppunivariate::ispan x, Held size_arg = {}, Held alpha_arg = {}, Held beta_arg = {}, double tol = 1e-10, int iterlim = 500) {
  std::vector<std::string> warnings;
  const Held size = size_arg;
  const Held alpha = alpha_arg;
  const Held beta = beta_arg;

  const double N = size.supplied?size.value:std::numeric_limits<double>::quiet_NaN();
  if (size.supplied && (!std::isfinite(N) || N < 0 || N != std::floor(N) || N > 1e7))
    return invalid_argument(failure("`size` must be a nonnegative integer (at most 1e7)."));
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double a = alpha.supplied ? alpha.value : nan;
  const double b = beta.supplied ? beta.value : nan;
  if (alpha.supplied && !(std::isfinite(a) && a > 0))
    return invalid_argument(failure("`alpha` must be a finite positive number."));
  if (beta.supplied && !(std::isfinite(b) && b > 0))
    return invalid_argument(failure("`beta` must be a finite positive number."));
  const auto res = cppunivariate::bbinom_mle(x, N, tol, iterlim, a, b);
  const auto o = cppunivariate::outcome(res);
  const auto done = [&](FitResult out) {
    if(!res.maximizer_shape_ray.empty())out.extra_vectors.push_back({"maximizer_shape_ray",res.maximizer_shape_ray});
    if(!res.free_positive_shapes.empty())out.extra_vectors.push_back({"free_positive_shapes",res.free_positive_shapes});
    if (res.status == cppunivariate::BbinomStatus::Ok && o.kind == cppunivariate::OutcomeKind::Estimate && !out.error.empty() && out.payload_kind != PayloadKind::Comparison)
      return overridden(std::move(out), static_cast<int>(res.status));
    return with_outcome(std::move(out), o, static_cast<int>(res.status),{{"size",size_arg.supplied},{"alpha",alpha_arg.supplied},{"beta",beta_arg.supplied}});
  };
  if (o.kind == cppunivariate::OutcomeKind::Estimate && !o.unique &&
      res.maximizers.size) {
    FitResult out;
    out.estimates = {{"size", res.size}, {"alpha", res.alpha}, {"beta", res.beta}};
    out.logLik = res.logLik;
    out.has_fixed = true;
    if (size.supplied) out.fixed.push_back("size");
    if (alpha.supplied) out.fixed.push_back("alpha");
    if (beta.supplied) out.fixed.push_back("beta");
    out.iterations = res.iterations;
    out.has_iterations = res.status == cppunivariate::BbinomStatus::Ok;
    attach_maximizer_set(out, res.maximizers, "bbinom", [&](const auto&) { return out.logLik; });
    return done(std::move(out));
  }
  if(res.status==cppunivariate::BbinomStatus::Unsupported)return done(failure("Estimating size together with both shapes is not implemented. It would require comparing the fits at every finite size, including their binomial and two-point limits, with the negative binomial and Poisson limits, and no usable bound on large sizes is known."));
  if(res.stop_detail.accuracy_stop!=cppunivariate::AccuracyStop::None)return done(stop_failure(failure("bbinom numerical accuracy failure: requested coefficient accuracy cannot be established."),res.stop_detail,outcome_payload(o),{"size","alpha","beta"}));
  if(res.accuracy_failure)return done(stop_failure(failure("bbinom numerical accuracy failure: the returned coefficients cannot be resolved to the requested tolerance in the local refinement."),res.stop_detail,outcome_payload(o),{"size","alpha","beta"}));
  if(res.status==cppunivariate::BbinomStatus::FaceUnresolved && !size.supplied && res.stop_detail.budget_exhausted)return done(stop_failure(failure("No size visited in the bounded search beats the negative binomial limit; a larger finite maximum is not excluded. For the limit use `mlnbinom(x, size = alpha)`."),res.stop_detail,outcome_payload(o),{"size","alpha","beta"}));
  if(res.status!=cppunivariate::BbinomStatus::Ok && res.stop_detail.budget_exhausted)return done(stop_failure(failure("Beta-binomial search exhausted its work budget before certifying the maximum. Raising iterlim may resolve this stop."),res.stop_detail,outcome_payload(o),{"size","alpha","beta"}));
  PayloadKind stop_kind=PayloadKind::None;
  switch(res.status) {
    case cppunivariate::BbinomStatus::NbinomLimit: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::BinomialLimit: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::TwoPointLimit: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::PointMass: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::Unidentified: stop_kind=PayloadKind::Comparison;break;
    case cppunivariate::BbinomStatus::SizeBudget: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::ProfileTie: stop_kind=PayloadKind::Comparison;break;
    case cppunivariate::BbinomStatus::FaceUnresolved: stop_kind=outcome_payload(o);break;
    case cppunivariate::BbinomStatus::IterationFailure: stop_kind=outcome_payload(o);break;
    default:break;
  }
  const auto stopped_fail = [&](const std::string& format, const auto&... arguments) {
    auto out=failure(binding_message(format,arguments...));
    if(stop_kind==PayloadKind::None)return out;
    return comparison_payload(stop_failure(out,res.stop_detail,stop_kind,{"size","alpha","beta"}),o,
      cppunivariate::comparison_choice(res),{{"size",size_arg},{"alpha",alpha_arg},{"beta",beta_arg}});
  };

  const std::string n_txt = std::to_string(static_cast<long long>(std::isfinite(N)?N:0));
  switch (res.status) {
    case cppunivariate::BbinomStatus::Ok:
      break;
    case cppunivariate::BbinomStatus::SizeTooSmall:
      return done(stopped_fail("`size` is smaller than `max(x)`."));
    case cppunivariate::BbinomStatus::NbinomLimit:
      return done(stopped_fail("No finite size maximizes the likelihood. The supremum is the negative binomial limit "
                 "as `size` and `beta` grow together. Use `mlnbinom(x, size = alpha)`."));
    case cppunivariate::BbinomStatus::BinomialLimit:
      return done(stopped_fail("The maximum likelihood estimator does not exist: the likelihood increases "
                 "toward the binomial distribution as `alpha + beta` grows. Use `mlbinom(x, size = " + n_txt + ")` instead."));
    case cppunivariate::BbinomStatus::TwoPointLimit:
      return done(stopped_fail("The maximum likelihood estimator does not exist: every observation is 0 or "
                 "`size`, and the likelihood increases toward the two-point distribution on "
                 "{0, size} as `alpha` and `beta` tend to 0 with `alpha / (alpha + beta)` "
                 "fixed. Its probability of `size` is `mean(x == size)`, the fit of "
                 "`mlbinom(x / " + n_txt + ", size = 1)`."));
    case cppunivariate::BbinomStatus::PointMass:
      if (!size.supplied) return done(stopped_fail("The maximum likelihood estimator does not exist: the likelihood approaches a point mass at the common positive count."));
      return done(stopped_fail("The maximum likelihood estimator does not exist: all observations equal 0 "
                 "or all equal `size`, and the likelihood increases toward a point mass. "
                 "Use `mlbinom(x, size = " + n_txt + ")` instead."));
    case cppunivariate::BbinomStatus::Unidentified:
      if (!size.supplied) return done(stopped_fail("With all counts zero, size zero attains the maximum and the free shape is not identified."));
      if (N == 0) return done(stopped_fail("With `size = 0` the beta-binomial parameters are not identified."));
      return done(stopped_fail("With `size = 1` the beta-binomial is a Bernoulli distribution and "
                 "`alpha + beta` is not identified. Use `mlbinom(x, size = 1)`, or hold "
                 "`alpha` or `beta` fixed."));
    case cppunivariate::BbinomStatus::InvalidInput:
      return done(stopped_fail("Beta-binomial fitting needs nonempty nonnegative counts, positive "
                 "`tol` and positive `iterlim`."));
    case cppunivariate::BbinomStatus::SizeBudget:
      return done(stopped_fail("Beta-binomial search exhausted its work budget before certifying the maximum. Raising iterlim may resolve this stop."));
    case cppunivariate::BbinomStatus::ProfileTie:
      return done(stopped_fail(size.supplied ? "Beta-binomial finite maxima or a limit face have an unresolved numerical tie." : "Beta-binomial free-size profiles have an unresolved numerical tie."));
    case cppunivariate::BbinomStatus::FaceUnresolved:
      return done(stopped_fail(size.supplied ? "Beta-binomial fixed-size search cannot resolve the binomial face against finite shapes within numerical precision or the work budget." : "Beta-binomial free-size search cannot resolve the negative binomial face against larger finite sizes."));
    default:
      return done(stopped_fail("Beta-binomial MLE failed to certify the maximum and coefficient accuracy."));
  }
  if (!std::isfinite(res.alpha) || !std::isfinite(res.beta) || !std::isfinite(res.logLik))
    return done(stopped_fail("Beta-binomial MLE failed to certify the maximum and coefficient accuracy."));
  std::vector<std::string> fixed;
  if (size.supplied) fixed.push_back("size");
  if (alpha.supplied) fixed.push_back("alpha");
  if (beta.supplied) fixed.push_back("beta");
  return done([&]() { FitResult out; out.warnings = warnings; out.estimates = {{"size",res.size},{"alpha",res.alpha},{"beta",res.beta}};  out.logLik = res.logLik; out.iterations = res.iterations; out.has_iterations = true; out.fixed = fixed; out.has_fixed = true; return out; }());

}
}
