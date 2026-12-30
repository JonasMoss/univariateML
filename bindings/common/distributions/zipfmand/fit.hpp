#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/zipfmand/mle.hpp"

namespace umvl_binding {
inline FitResult fit_zipfmand(cppunivariate::ispan x, Held N_arg = {}, Held s_arg = {},
                              Held v_arg = {}, double tol=1e-10, int iterlim=200) {
  if (N_arg.supplied && !cppunivariate::zipfmand_detail::valid(N_arg.value,0,0))
    return invalid_argument(failure("N must be a positive integer at most 2147483647 or NULL."));
  if (s_arg.supplied && !std::isfinite(s_arg.value))
    return invalid_argument(failure("Held s must be finite."));
  if (v_arg.supplied && (!std::isfinite(v_arg.value) || v_arg.value<=-1))
    return invalid_argument(failure("Held v must be finite and greater than -1."));
  const auto r=cppunivariate::zipfmand_mle(x,N_arg.supplied ? N_arg.value : NAN,
      tol,iterlim,s_arg.supplied ? s_arg.value : NAN,v_arg.supplied ? v_arg.value : NAN);
  const auto o=cppunivariate::outcome(r);
  FitResult out;
  switch (r.status) {
    case cppunivariate::ZipfmandStatus::Ok:
      out.estimates={{"N",r.N},{"s",r.s},{"v",r.v}};
      if (N_arg.supplied) out.fixed.push_back("N");
      if (s_arg.supplied) out.fixed.push_back("s");
      if (v_arg.supplied) out.fixed.push_back("v");
      out.has_fixed=true;
      out.logLik=r.logLik; out.iterations=r.iterations; out.has_iterations=true;
      out.extra.emplace_back("certified",r.certified ? 1 : 0);
      attach_maximizer_set(out,r.maximizers,"zipfmand",[&](const auto&) {return r.logLik;});
      break;
    case cppunivariate::ZipfmandStatus::PointMass:
      out=failure("No finite MLE exists. The likelihood approaches a point mass."); break;
    case cppunivariate::ZipfmandStatus::InvalidInput:
      out=failure("Zipf-Mandelbrot requires integer ranks in 1..N, positive finite tol and positive iterlim."); break;
    case cppunivariate::ZipfmandStatus::FaceUnresolved:
      out=failure("The search could not separate a finite maximum from the limiting rank laws."); break;
    case cppunivariate::ZipfmandStatus::Budget:
      out=failure("Zipf-Mandelbrot exhausted the solver budget. Increase iterlim."); break;
    case cppunivariate::ZipfmandStatus::Numerical:
    case cppunivariate::ZipfmandStatus::Accuracy:
      out=failure("Zipf-Mandelbrot could not verify the requested coefficient accuracy."); break;
  }
  if (outcome_payload(o)!=PayloadKind::None)
    out=stop_failure(std::move(out),r.stop_detail,outcome_payload(o),{"N","s","v"});
  return with_outcome(std::move(out),o,static_cast<int>(r.status),
                      {{"N",N_arg.supplied},{"s",s_arg.supplied},{"v",v_arg.supplied}});
}
}
