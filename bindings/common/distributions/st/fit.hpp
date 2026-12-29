#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/st/mle.hpp"
namespace umvl_binding {
inline FitResult fit_st(cppunivariate::span x,Held xi_arg={},Held omega_arg={},Held alpha_arg={},Held nu_arg={},double tol=1e-10,int iterlim=200) {

 const auto fail=[](const std::string& s){return failure(s);};
 const double nan=cppunivariate::special::kNaN;
 const double xi=xi_arg.supplied?xi_arg.value:nan,omega=omega_arg.supplied?omega_arg.value:nan,alpha=alpha_arg.supplied?alpha_arg.value:nan,nu=nu_arg.supplied?nu_arg.value:nan;
 if((xi_arg.supplied&&!std::isfinite(xi))||(omega_arg.supplied&&(!std::isfinite(omega)||omega<=0))||(alpha_arg.supplied&&!std::isfinite(alpha))||(nu_arg.supplied&&(!std::isfinite(nu)||nu<=0)))return invalid_argument(fail("Held xi and alpha must be finite; omega and nu must be finite and positive."));
 const auto r=cppunivariate::st_mle(x,tol,iterlim,xi,omega,alpha,nu);
  const auto o = cppunivariate::outcome(r);
  const auto done = [&](FitResult out) {
    if (o.kind == cppunivariate::OutcomeKind::Estimate)
      attach_maximizer_set(out, r.maximizers, "st", [&](const auto&) { return r.logLik; });
    if (o.kind == cppunivariate::OutcomeKind::Estimate && !out.error.empty() && out.payload_kind != PayloadKind::Comparison)
      return overridden(std::move(out), static_cast<int>(r.status));
    return with_outcome(std::move(out), o, static_cast<int>(r.status),{{"xi",xi_arg.supplied},{"omega",omega_arg.supplied},{"alpha",alpha_arg.supplied},{"nu",nu_arg.supplied}});
  };

  if(r.reason==9)return done(stop_failure(fail("Skew-t likelihood has an unattained shape-escape supremum: observations at the held endpoint retain factor one, so the closed half-law has a different endpoint likelihood."),r.stop_detail,outcome_payload(o),{"mu","nu","sigma"},"unavailable:st-shape-escape"));
  if(r.stop_detail.accuracy_stop!=cppunivariate::AccuracyStop::None)return done(stop_failure(failure("st numerical accuracy failure: requested coefficient accuracy cannot be established."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
  if(r.accuracy_failure)return done(stop_failure(fail("st numerical accuracy failure: final Newton refinement did not converge to the requested coefficient tolerance; increase iterlim or inspect conditioning."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
 if(r.stop_detail.comparison_tie || r.budget_exhausted) {
  const std::string message=r.certified&&r.stop_detail.comparison_tie?"Skew-t constant-data supremum is tied between the two limiting faces.":r.budget_exhausted?"Skew-t certificate budget exhausted; increase `iterlim`.":r.reason==2?"Skew-normal limiting-face comparison failed.":r.reason==3?"Half-t limiting-face comparison failed.":"Skew-t numerical search reached an unresolved limiting region.";
  return done(comparison_payload(stop_failure(fail(message),r.stop_detail,r.stop_detail.comparison_tie?PayloadKind::Comparison:outcome_payload(o),{"xi","omega","alpha","nu"}),o,cppunivariate::comparison_choice(r),{{"xi",xi_arg},{"omega",omega_arg},{"alpha",alpha_arg},{"nu",nu_arg}}));
 }
 switch(r.status){
 case cppunivariate::StStatus::UnsupportedSample:return done(fail("Fully free skew-t fitting requires at least three observations for nonconstant data."));
 case cppunivariate::StStatus::InvalidInput:return done(fail("Skew-t fitting requires finite data and valid parameters."));
 case cppunivariate::StStatus::Unbounded:return done(stop_failure(fail("Skew-t likelihood is unbounded through scale collapse at a tied observation."),r.stop_detail,outcome_payload(o),{},""));
 case cppunivariate::StStatus::ScaleBoundary:
  if(r.reason==6)return done(stop_failure(fail("Skew-t likelihood has an unattained scale-collapse supremum."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
  return done(fail("Skew-t scale collapse is at equality; a regular maximum is not resolved."));
 case cppunivariate::StStatus::NumericalFailure:
  if(r.reason==8)return done(fail("Skew-t standardization cannot represent the finite data range."));
  if(r.reason==1)return done(fail("Skew-t location-scale profiles failed the score check."));
  if(r.reason==2)return done(fail("Skew-normal limiting-face comparison failed."));
  if(r.reason==3)return done(fail("Half-t limiting-face comparison failed."));
  if(r.reason==10)return done(stop_failure(fail("At `alpha = 0` the model is Student-t, and its global comparison is unresolved: roots, enclosures or arithmetic bounds could not be closed."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
  if(r.reason==11)return done(stop_failure(fail("At alpha = 0 the Cauchy fit at nu = 1 is verified. The Student-t search could not exclude a better fit at larger degrees of freedom."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
  if(r.reason==4)return done(fail("Skew-t joint search did not resolve a finite maximum above the profiled candidates."));
  return done(stop_failure(fail("Skew-t numerical search reached an unresolved limiting region."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha","nu"}));
 case cppunivariate::StStatus::SkewNormalBoundary:return done(stop_failure(fail("The degrees of freedom escape to infinity; use `mlsn`."),r.stop_detail,outcome_payload(o),{"xi","omega","alpha"},"sn"));
 case cppunivariate::StStatus::RightHalfTBoundary:return done(stop_failure(fail("The shape escapes to infinity; use `mlht`."),r.stop_detail,outcome_payload(o),{"nu","mu","sigma"},"ht"));
 case cppunivariate::StStatus::LeftHalfTBoundary:return done(stop_failure(fail("The shape escapes to minus infinity; use `mlht` on `-x`."),r.stop_detail,outcome_payload(o),{"nu","mu","sigma"},"unavailable:reflected-half-t"));
 case cppunivariate::StStatus::RightHalfNormalBoundary:return done(stop_failure(fail("The shape and degrees of freedom escape to infinity; use `mlhnorm`."),r.stop_detail,outcome_payload(o),{"mu","sigma"},"hnorm"));
 case cppunivariate::StStatus::LeftHalfNormalBoundary:return done(stop_failure(fail("The shape and degrees of freedom escape jointly; use `mlhnorm` on `-x`."),r.stop_detail,outcome_payload(o),{"mu","sigma"},"unavailable:reflected-half-normal"));
 case cppunivariate::StStatus::Ok:break;
 }
 FitResult out;out.estimates={{"xi",r.xi},{"omega",r.omega},{"alpha",r.alpha},{"nu",r.nu}};out.logLik=r.logLik;out.iterations=r.iterations;out.has_iterations=true;out.has_fixed=true;
 if(xi_arg.supplied)out.fixed.push_back("xi");if(omega_arg.supplied)out.fixed.push_back("omega");if(alpha_arg.supplied)out.fixed.push_back("alpha");if(nu_arg.supplied)out.fixed.push_back("nu");
 out.has_restricted=true;if(r.restricted&64u)out.restricted.emplace_back("nu","lower");return done(out);
}
}
