#pragma once

#include "../../fit.hpp"
#include "cppunivariate/distributions/nig/mle.hpp"

namespace umvl_binding {

inline FitResult fit_nig(cppunivariate::span x,Held alpha_arg={},Held beta_arg={},
                         Held delta_arg={},Held mu_arg={},double tol=1e-10,int iterlim=200) {
  const auto fail=[](const std::string& message){ return failure(message,{}); };
  const double alpha=alpha_arg.supplied?alpha_arg.value:NAN;
  const double beta=beta_arg.supplied?beta_arg.value:NAN;
  const double delta=delta_arg.supplied?delta_arg.value:NAN;
  const double mu=mu_arg.supplied?mu_arg.value:NAN;
  if ((alpha_arg.supplied && (!(alpha>0) || !std::isfinite(alpha))) ||
      (beta_arg.supplied && !std::isfinite(beta)) ||
      (delta_arg.supplied && (!(delta>0) || !std::isfinite(delta))) ||
      (mu_arg.supplied && !std::isfinite(mu)) ||
      (alpha_arg.supplied && beta_arg.supplied && !(alpha>std::abs(beta))))
    return invalid_argument(fail("Held NIG coefficients require finite alpha > abs(beta), delta > 0, and finite mu wherever specified."));
  const auto r=cppunivariate::nig_mle(x,tol,iterlim,alpha,beta,delta,mu);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"alpha",alpha_arg.supplied},
      {"beta",beta_arg.supplied},{"delta",delta_arg.supplied},{"mu",mu_arg.supplied}};
  const auto done=[&](FitResult result){return with_outcome(std::move(result),o,static_cast<int>(r.status),held);};
  const auto stop=[&](const std::string& message){
    return done(stop_failure(fail(message),r.stop_detail,outcome_payload(o),{"alpha","beta","delta","mu"}));
  };
  switch (r.status) {
    case cppunivariate::NigStatus::Unbounded: return stop("The NIG likelihood is unbounded at a concentrating atom.");
    case cppunivariate::NigStatus::NormalLimit:
      if (mu_arg.supplied && beta_arg.supplied)
        return stop(r.limit_proved ?
            "The NIG likelihood has its supremum at a normal limit with mean equal to held mu plus held beta times variance." :
            "The NIG likelihood selects a normal limit within the numerical margin, with mean equal to held mu plus held beta times variance.");
      return stop(r.limit_proved ? "The NIG likelihood has its supremum at a normal limit. Use `mlnorm`." :
                                  "The NIG likelihood selects a normal limit within the numerical margin. Use `mlnorm`.");
    case cppunivariate::NigStatus::InvGaussLimit:
      if (r.stop_detail.limit_model==cppunivariate::StopModel::ReflectedInvGauss)
        return stop("The NIG likelihood selects a reflected inverse Gaussian limit within the numerical margin.");
      return stop("The NIG likelihood selects a translated inverse Gaussian limit within the numerical margin.");
    case cppunivariate::NigStatus::InvalidData: return done(fail("NIG requires nonempty finite data."));
    case cppunivariate::NigStatus::InvalidFixed: return done(invalid_argument(fail("Invalid NIG held coefficients or fitting controls.")));
    case cppunivariate::NigStatus::NumericalFailure:
      return stop("The NIG likelihood search could not establish coefficient accuracy or resolve a higher likelihood witness.");
    case cppunivariate::NigStatus::Ok: break;
  }
  FitResult result;
  result.estimates={{"alpha",r.alpha},{"beta",r.beta},{"delta",r.delta},{"mu",r.mu}};
  result.logLik=r.logLik;
  result.iterations=r.iterations;
  result.has_iterations=true;
  for (const auto& entry:held) if (entry.second) result.fixed.push_back(entry.first);
  result.has_fixed=true;
  return done(std::move(result));
}
} // namespace umvl_binding
