#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/powbend/mle.hpp"

namespace umvl_binding {
inline FitResult fit_powbend(cppunivariate::ispan x, Held s_arg = {}, Held omega_arg = {},
                             double tol=1e-10, int iterlim=200) {
  if (s_arg.supplied && !std::isfinite(s_arg.value))
    return invalid_argument(failure("Held s must be finite."));
  if (omega_arg.supplied && (!std::isfinite(omega_arg.value) || omega_arg.value<0 ||
      (omega_arg.value==0 && s_arg.supplied && s_arg.value<=1)))
    return invalid_argument(failure("Held omega must be finite and nonnegative. Zero requires s > 1."));
  const auto r=cppunivariate::powbend_mle(x,tol,iterlim,s_arg.supplied ? s_arg.value : NAN,
                                          omega_arg.supplied ? omega_arg.value : NAN);
  const auto o=cppunivariate::outcome(r);
  FitResult out;
  switch (r.status) {
    case cppunivariate::PowbendStatus::Ok:
      out.estimates={{"s",r.s},{"omega",r.omega}};
      if (s_arg.supplied) out.fixed.push_back("s");
      if (omega_arg.supplied) out.fixed.push_back("omega");
      out.has_fixed=true;
      out.logLik=r.logLik; out.iterations=r.iterations; out.has_iterations=true;
      break;
    case cppunivariate::PowbendStatus::PointMass:
      out=failure("No finite MLE exists. The likelihood approaches a point mass."); break;
    case cppunivariate::PowbendStatus::AdjacentLimit:
      out=failure("No finite MLE exists. The likelihood approaches an adjacent two-point law."); break;
    case cppunivariate::PowbendStatus::InvalidInput:
      out=failure("Power-bend requires positive integer data, positive finite tol and positive iterlim."); break;
    case cppunivariate::PowbendStatus::FaceUnresolved:
      out=failure("The inward score at the zeta member is unresolved."); break;
    case cppunivariate::PowbendStatus::Budget:
      out=failure("Power-bend exhausted the solver budget. Increase iterlim."); break;
    case cppunivariate::PowbendStatus::Numerical:
    case cppunivariate::PowbendStatus::Accuracy:
      out=failure("Power-bend could not verify the requested coefficient accuracy."); break;
  }
  if (outcome_payload(o)!=PayloadKind::None)
    out=stop_failure(std::move(out),r.stop_detail,outcome_payload(o),{"s","omega"});
  return with_outcome(std::move(out),o,static_cast<int>(r.status),
                      {{"s",s_arg.supplied},{"omega",omega_arg.supplied}});
}
}
