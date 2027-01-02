#pragma once
#include "../../fit.hpp"
#include "cppunivariate/distributions/pearson4/mle.hpp"

namespace umvl_binding {
inline FitResult fit_pearson4(cppunivariate::span x,Held location_arg={},Held scale_arg={},
                              Held m_arg={},Held nu_arg={},double tol=1e-10,int iterlim=200) {
  for (const Held& h:{location_arg,scale_arg,m_arg,nu_arg})
    if (h.supplied && (h.length!=1 || !std::isfinite(h.value)))
      return invalid_argument(failure("Held Pearson IV coefficients must be finite scalars.",{}));
  const auto value=[](Held h) {return h.supplied ? h.value : NAN;};
  const auto r=cppunivariate::pearson4_mle(x,value(location_arg),value(scale_arg),
                                          value(m_arg),value(nu_arg),tol,iterlim);
  const auto o=cppunivariate::outcome(r);
  const std::vector<std::pair<std::string,bool>> held{{"location",location_arg.supplied},
      {"scale",scale_arg.supplied},{"m",m_arg.supplied},{"nu",nu_arg.supplied}};
  const auto done=[&](FitResult out) {
    return with_outcome(std::move(out),o,static_cast<int>(r.status),held);
  };
  const auto stop=[&](const std::string& text) {
    return done(stop_failure(failure(text,{}),r.stop_detail,outcome_payload(o),
                             {"location","scale","m","nu"}));
  };
  switch (r.status) {
    case cppunivariate::Pearson4Status::InvalidArgument:
      return done(invalid_argument(failure("Pearson IV requires scale > 0, m > 0.5 and positive controls.",{})));
    case cppunivariate::Pearson4Status::InvalidInput:
      return done(failure("Pearson IV requires nonempty finite data.",{}));
    case cppunivariate::Pearson4Status::Unbounded:
      return stop("The Pearson IV likelihood is unbounded.");
    case cppunivariate::Pearson4Status::UnsupportedSample:
      return stop("Fully free Pearson type IV fitting requires at least three observations for nonconstant data.");
    case cppunivariate::Pearson4Status::Unattained:
      return stop("The Pearson IV likelihood has an unattained supremum at scale zero.");
    case cppunivariate::Pearson4Status::Unresolved:
      return stop("The Pearson IV likelihood comparison is unresolved.");
    case cppunivariate::Pearson4Status::IterationFailure:
      return stop("The Pearson IV fit did not converge. Increase iterlim.");
    case cppunivariate::Pearson4Status::NumericalFailure:
      return stop("The Pearson IV fit could not establish numerical accuracy.");
    case cppunivariate::Pearson4Status::Ok: break;
  }
  FitResult out;
  out.estimates={{"location",r.location},{"scale",r.scale},{"m",r.m},{"nu",r.nu}};
  out.logLik=r.logLik;
  out.iterations=r.iterations;
  out.has_iterations=true;
  for (const auto& h:held) if (h.second) out.fixed.push_back(h.first);
  out.has_fixed=true;
  if (r.restricted) out.restricted.emplace_back("m","lower");
  out.has_restricted=true;
  attach_maximizer_set(out,r.maximizers,"pearson4",[&](const auto& p) {
    double ll=0;
    for (double v:x) ll+=cppunivariate::distributions::dpearson4(v,p[0],p[1],p[2],p[3],true);
    return ll;
  });
  return done(std::move(out));
}
} // namespace umvl_binding
