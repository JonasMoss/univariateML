// Symmetric q-Gaussian, signed inverse degrees of freedom.
#pragma once
#include "search.hpp"

namespace cppunivariate {

inline QgaussResult qgauss_mle(span x, double tol = 1e-10, int maxit = 200,
                               double mu = NAN, double sigma = NAN, double eta = NAN) {
  if (!std::isnan(eta)) return qgauss_fixed(x,eta,mu,sigma,tol,maxit);
  namespace cond = qgauss_fixed_detail;
  const bool location = std::isnan(mu), scale = std::isnan(sigma);
  if (!(tol > 0 && std::isfinite(tol) && maxit > 0) ||
      (!location && !std::isfinite(mu)) || (!scale && !(sigma > 0 && std::isfinite(sigma))))
    return cond::stop(eta,QgaussStatus::InvalidArgument);
  if (x.empty()) return cond::stop(eta,QgaussStatus::InvalidInput);
  for (double v : x) if (!std::isfinite(v)) return cond::stop(eta,QgaussStatus::InvalidInput);
  maxit = static_cast<int>(solver_budget(maxit));
  const auto extremes = std::minmax_element(x.begin(),x.end());
  const double lo = *extremes.first, hi = *extremes.second, n = x.size();
  auto uniform = qgauss_fixed(x,-1,mu,sigma,tol,maxit);
  if (uniform.status == QgaussStatus::Ok) uniform.restricted = 16u;
  if (!scale && uniform.status != QgaussStatus::OutsideSupport) return uniform;
  if (scale && !location && std::find(x.begin(),x.end(),mu) != x.end())
    return cond::stop(eta,QgaussStatus::Unbounded);

  qgauss_profile::Search search{x,mu,sigma,tol,maxit};
  QgaussResult face;
  if (scale && location) {
    std::vector<double> sorted(x.begin(),x.end());
    std::sort(sorted.begin(),sorted.end());
    for (std::size_t i=0, j; i<sorted.size(); i=j) {
      j = i+1;
      while (j<sorted.size() && sorted[j]==sorted[i]) ++j;
      if (j-i > x.size()/2) return cond::stop(eta,QgaussStatus::Unbounded);
      if (2*(j-i)==x.size()) {
        if (sorted[x.size()/2-1]==lo && sorted[x.size()/2]==hi) return uniform;
        face = cond::collapse(x,sorted[i],1);
        search.collapse = face.stop_detail.loglik_lower;
      }
    }
  }
  if (scale && !location && lo == hi) return uniform;
  if (maxit < 2) return cond::stop(eta,QgaussStatus::IterationFailure,maxit);
  if (scale) search.accept(uniform);
  const auto normal = search.at(0);
  if (!scale) {
    const double end = search.tail();
    search.cover_scale(lo,hi,end);
  } else {
    if (location) {
      if (!search.student()) search.complete = false;
    } else {
      double min_log_scale = INFINITY;
      for (double v : x) min_log_scale = std::min(min_log_scale,special::log_abs_difference(v,mu));
      const auto end = search.at(search.tail());
      search.cover(normal,end,-1,min_log_scale);
    }
    // Signed uniform neighborhood from the endpoint multiplicities.
    // For a held center retaining one extreme observation always suffices.
    const double l = std::count(x.begin(),x.end(),lo), h = std::count(x.begin(),x.end(),hi);
    const double k = location ? l+h : 1;
    const double entropy = location ? l*std::log(l/k)+h*std::log(h/k) : 0;
    const double m = n/((location ? 8 : 4)*k)*std::exp(-(n*(2-2*std::log(2.))+entropy)/k);
    const double cusp = -1/(1+2*m);
    const double log_width = location ? special::log_abs_difference(hi,lo) :
        std::log(2.)+std::max(special::log_abs_difference(hi,mu),special::log_abs_difference(lo,mu));
    search.cover({-1,-n*log_width},normal,cusp,0);
  }
  auto& r = search.best;
  if (std::isfinite(search.collapse) &&
      (r.status != QgaussStatus::Ok || r.logLik <= face.stop_detail.loglik_upper)) {
    if (!search.complete || !(std::max(r.logLik,search.witness) < search.collapse)) {
      face.status = QgaussStatus::Unresolved;
      face.stop_detail.loglik_upper = INFINITY;
    }
    return face;
  }
  if (r.status != QgaussStatus::Ok || search.witness > r.logLik+search.margin(r.logLik)) {
    auto bad = cond::stop(eta,QgaussStatus::IterationFailure,search.evaluations);
    if (search.evaluations >= certificate_budget(maxit)) {
      bad.status = QgaussStatus::Budget;
      bad.stop_detail.budget_exhausted = true;
    }
    bad.stop_detail.loglik_lower = search.witness;
    bad.stop_detail.loglik_upper = INFINITY;
    return bad;
  }
  r.restricted = r.eta == -1 ? 16u : (location && scale && r.eta == 1 ? 32u : 0u);
  r.iterations = search.evaluations;
  r.certified = r.singleton_proved = search.complete;
  record_accuracy(r,tol,{r.mu,r.sigma,r.eta},{location ? std::max(std::abs(r.mu),r.sigma) : 0,
                                             scale ? r.sigma : 0,std::max(1.,std::abs(r.eta))});
  if (r.stop_detail.accuracy_stop != AccuracyStop::None) r.status = QgaussStatus::NumericalFailure;
  return r;
}

}  // namespace cppunivariate
