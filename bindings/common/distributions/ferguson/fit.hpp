#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/ferguson/mle.hpp"

namespace umvl_binding {
inline FitResult fit_ferguson(cppunivariate::span x,Held theta={},double tol=1e-10,int iterlim=512) {
  if (theta.supplied && (theta.length!=1 || !cppunivariate::ferguson_detail::valid(theta.value)))
    return invalid_argument(failure("theta must be a scalar in [0, 1].",{}));
  const auto r=cppunivariate::ferguson_mle(x,theta.supplied ? theta.value : NAN,tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  FitResult out;
  switch (r.status) {
    case cppunivariate::FergusonStatus::InvalidArgument:
      out=invalid_argument(failure("Ferguson requires theta in [0, 1] and positive controls.",{}));
      break;
    case cppunivariate::FergusonStatus::InvalidInput:
      out=failure("Ferguson requires nonempty finite data in [-1, 1] with positive density.",{});
      break;
    case cppunivariate::FergusonStatus::Budget:
      out=stop_failure(failure("Ferguson exhausted its search budget. Increase iterlim.",{}),
                       r.stop_detail,outcome_payload(o),{"theta"});
      break;
    case cppunivariate::FergusonStatus::NumericalFailure:
      out=stop_failure(failure("Ferguson could not establish numerical accuracy.",{}),
                       r.stop_detail,outcome_payload(o),{"theta"});
      break;
    case cppunivariate::FergusonStatus::Ok:
      out.estimates={{"theta",r.theta}};
      out.logLik=r.logLik;
      out.has_fixed=true;
      out.iterations=r.iterations;
      out.has_iterations=true;
      if (theta.supplied) out.fixed.push_back("theta");
      break;
  }
  return with_outcome(std::move(out),o,static_cast<int>(r.status),{{"theta",theta.supplied}});
}
} // namespace umvl_binding
