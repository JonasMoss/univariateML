// Sichel counts. The log-intensity kernels are those of the GIG
// distribution before and after observing n Poisson events.
#pragma once
#include "../poilog/mixed.hpp"
#include "../gig/dpqr.hpp"

namespace cppunivariate { namespace sichel_detail {
typedef ExtendedReal Real;
struct Posterior {
  mixed_count::Joint peak;
  gig_detail::Kernel kernel;
  template<class Add> void visit(bool left, Add add) const {kernel.side(left).visit(add);}
  Real normalizer() const {return kernel.normalizer();}
};

struct Prior {
  Real lambda, chi, psi;
  gig_detail::Kernel kernel;
  Prior(Real l,Real c,Real p) : lambda(l),chi(c),psi(p),
    kernel(l,std::log(c)-gig_detail::log2_value,std::log(p)-gig_detail::log2_value) {}
  Real mode() const {return kernel.mode;}
  Real loss(Real d) const {return kernel.loss(d);}
  Real normalizer() const {return kernel.normalizer();}
  Real area(Real d, bool left) const {return kernel.side(left).beyond(d).mass();}
  Posterior posterior(Real n) const {
    const Real a=std::log(chi)-gig_detail::log2_value, b=std::log1p(psi/2);
    const gig_detail::Kernel k(lambda+n,a,b);
    Real dx=k.mode-mode(),dy=n>0 ? k.mode-std::log(n) : k.mode;
    // The posterior score at the prior mode is n - exp(mode).
    // At the log-Gamma mode it is lambda + chi/(2n) - n psi/2.
    // Use these residuals to recover displacements in concentrated laws.
    const Real h=std::exp(k.log_p)+std::exp(k.log_q);
    if (std::abs(dx)<.1 && std::isfinite(h)) {
      const Real rate=std::exp(mode()), p=std::exp(kernel.log_p), q=std::exp(kernel.log_q);
      dx=2*std::atanh((n-rate)/(p+q+rate+h));
    }
    if (n>0 && std::abs(dy)<.1 && std::isfinite(h)) {
      const Real u=chi/(2*n),v=n*(psi/2);
      dy=2*std::atanh((lambda+u-v)/(u+v+n+h));
    }
    return {{dx,dy},k};
  }
};
} // namespace sichel_detail

namespace distributions {
inline double dsichel(double x, double lambda, double chi, double psi, bool log) {
  if (!gig_detail::valid(lambda,chi,psi) || std::isnan(x)) return special::kNaN;
  if (x<0 || !std::isfinite(x) || std::floor(x)!=x) return log ? special::kNegInf : 0;
  const auto lp=mixed_count::log_mass(x,sichel_detail::Prior(lambda,chi,psi));
  return log ? lp : std::exp(lp);
}

inline double psichel(double q, double lambda, double chi, double psi, bool lower_tail, bool log_p) {
  if (!gig_detail::valid(lambda,chi,psi)) return special::kNaN;
  const sichel_detail::Prior prior(lambda,chi,psi);
  return special::tail_probability(mixed_count::tails(q,prior),lower_tail,log_p);
}

inline double qsichel(double p, double lambda, double chi, double psi, bool lower_tail, bool log_p) {
  if (!gig_detail::valid(lambda,chi,psi)) return special::kNaN;
  const sichel_detail::Prior prior(lambda,chi,psi);
  return special::discrete_quantile(special::discrete_log_tails(p,lower_tail,log_p),
      0.,special::kPosInf,[&](double q){return mixed_count::tails(q,prior);},p,lower_tail,log_p);
}

template<typename Rng>
inline double rsichel(Rng& rng, double lambda, double chi, double psi) {
  if (!gig_detail::valid(lambda,chi,psi)) return special::kNaN;
  return rng.rpois(rgig(rng,lambda,chi,psi));
}
} } // namespace cppunivariate::distributions
