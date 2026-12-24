#pragma once
#include "mle.hpp"
#include "../../special/tails.hpp"
#include <cmath>
#include <limits>
namespace cppunivariate {
namespace distributions {
inline bool gpd_valid(double mu, double sigma, double xi) {
  return std::isfinite(mu) && std::isfinite(sigma) && sigma>0 && std::isfinite(xi);
}
inline double dgpd(double x, double mu, double sigma, double xi, bool log) {
  if (!gpd_valid(mu,sigma,xi) || std::isnan(x)) return std::numeric_limits<double>::quiet_NaN();
  double ll=-std::numeric_limits<double>::infinity();
  // R7a: at the finite upper endpoint, f -> 1/sigma for xi=-1,
  // zero for -1<xi<0, and infinity for xi<-1.
  if (std::isfinite(x) && ((xi==-1 && x==mu+sigma && x!=mu) ||
      (xi<0 && special::support_residual(x,mu,sigma,xi)==0))) {
    const double endpoint=xi==-1 ? -std::log(sigma) :
        (xi < -1 ? special::kPosInf : special::kNegInf);
    return log ? endpoint : std::exp(endpoint);
  }
  if (x>=mu && std::isfinite(x) && special::support_residual(x,mu,sigma,xi)>0)
    ll=-std::log(sigma)-(1+xi)*special::support_log_ratio(x,mu,sigma,xi);
  return log ? ll : std::exp(ll);
}
inline double pgpd(double q, double mu, double sigma, double xi, bool lower_tail, bool log_p) {
  if (!gpd_valid(mu,sigma,xi) || std::isnan(q)) return std::numeric_limits<double>::quiet_NaN();
  // Match the finite-density member's rounded quantile endpoint in both tails,
  // unless the scale is lost in mu+sigma: mu itself is no endpoint.
  if (xi==-1 && q==mu+sigma && q!=mu)
    return lower_tail ? (log_p ? 0 : 1) : (log_p ? special::kNegInf : 0);
  double ls=0;
  if (q>mu) ls=(!std::isfinite(q) || special::support_residual(q,mu,sigma,xi)<=0) ?
      -std::numeric_limits<double>::infinity() : -special::support_log_ratio(q,mu,sigma,xi);
  if (!lower_tail) return log_p ? ls : std::exp(ls);
  if (q>mu && -ls<std::numeric_limits<double>::min() && std::isfinite(q)) {
    // A subnormal hazard keeps its logarithm.
    const double v=special::support_offset(q,mu,sigma,xi);
    const double lp=std::abs(v)<1e-8 ? special::log_abs_difference(q,mu)-std::log(sigma)
        : std::log(std::abs(std::abs(v)<0.5 ? std::log1p(v) : xi*ls))-std::log(std::abs(xi));
    return log_p ? lp : std::exp(lp);
  }
  return log_p ? special::tails_from_log(ls,false).lower : -std::expm1(ls);
}
inline double qgpd(double p, double mu, double sigma, double xi, bool lower_tail, bool log_p) {
  if (!gpd_valid(mu,sigma,xi) || std::isnan(p) || (log_p ? p>0 : (p<0 || p>1)))
    return std::numeric_limits<double>::quiet_NaN();
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (tails.lower==special::kNegInf) return mu;
  if (tails.upper==special::kNegInf) return xi<0 ? special::support_endpoint(mu,sigma,xi) : special::kPosInf;
  // x = mu + sigma*expm1(xi*h)/xi with h = -log(upper).
  const auto h=special::two_word::hazard(p,lower_tail,log_p);
  return special::two_word::shifted_box_cox(mu,sigma,h.value,h.log,xi);
}
template <typename Rng>
inline double rgpd(Rng &rng, double mu, double sigma, double xi) {
  return qgpd(rng.runif(0,1),mu,sigma,xi,true,false);
}
} // namespace distributions
} // namespace cppunivariate
