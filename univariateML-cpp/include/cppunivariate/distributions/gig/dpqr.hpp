// Generalized inverse Gaussian, lambda real and chi,psi positive.
// See the family dossier for integration and rejection bounds.
#pragma once
#include "kernel.hpp"

namespace cppunivariate { namespace distributions {

inline double dgig(double x, double lambda, double chi, double psi, bool log) {
  if (!gig_detail::valid(lambda,chi,psi) || std::isnan(x)) return special::kNaN;
  if (!(x>0 && std::isfinite(x))) return log ? special::kNegInf : 0;
  const auto k = gig_detail::kernel(lambda,chi,psi);
  const auto y = std::log(ExtendedReal(x));
  const auto d = gig_detail::displacement(y-k.mode,x,lambda,chi,psi);
  const auto ld = -y-k.loss(d)-std::log(k.normalizer());
  return log ? ld : std::exp(ld);
}

inline double pgig(double q, double lambda, double chi, double psi, bool lower_tail, bool log_p) {
  if (!gig_detail::valid(lambda,chi,psi) || std::isnan(q)) return special::kNaN;
  if (!(q>0 && std::isfinite(q)))
    return special::tail_probability(special::tails_from_log(special::kNegInf,q<=0),lower_tail,log_p);
  const auto k = gig_detail::kernel(lambda,chi,psi);
  const auto y = gig_detail::displacement(std::log(ExtendedReal(q))-k.mode,q,lambda,chi,psi);
  const auto s = k.side(y<0);
  const auto d = std::abs(y), drop = s.drop(d);
  const auto tail = std::isinf(drop) ? -INFINITY :
      std::log(s.beyond(d).mass()/k.normalizer())-drop;
  return special::tail_probability(special::tails_from_log(tail,y<0),lower_tail,log_p);
}

inline double qgig(double p, double lambda, double chi, double psi, bool lower_tail, bool log_p) {
  const auto t = special::quantile_log_tails(p,lower_tail,log_p);
  if (!gig_detail::valid(lambda,chi,psi) || !t.valid) return special::kNaN;
  if (std::isinf(t.lower)) return 0;
  if (std::isinf(t.upper)) return special::kPosInf;
  const auto k = gig_detail::kernel(lambda,chi,psi);
  if (lambda==0 && t.lower==t.upper) return gig_detail::from_offset(k,0,lambda,chi,psi);
  const auto l = k.side(true).mass(), r = k.side(false).mass(), mass = l+r;
  const bool left = t.lower < std::log(l/mass);
  const auto s = k.side(left);
  const ExtendedReal target = left ? t.lower : t.upper;
  const auto result = [&](ExtendedReal d) { return gig_detail::from_offset(k,left ? -d : d,lambda,chi,psi); };
  // Outward log tail is concave. Its derivative is the negative
  // reciprocal of the integral divided by its endpoint height.
  ExtendedReal lo = 0, hi = s.width();
  for (int i=0; i<1024 && hi<4096 && s.drop(hi)<-target; ++i) hi *= 2;
  ExtendedReal d = hi/2;
  for (int i=0; i<160; ++i) {
    const auto a = s.beyond(d).mass();
    const auto e = std::log(a/mass)-s.drop(d)-target;
    if (std::isnan(e)) return special::kNaN;
    if (std::abs(e)*a < 1e-16 || hi-lo<1e-16 || d==lo || d==hi) return result(d);
    if (e>0) lo = d;
    else hi = d;
    const auto next = d+e*a;
    d = next>lo && next<hi ? next : (lo+hi)/2;
  }
  return special::kNaN;
}

// On each half use a rectangle of width w then an exponential
// envelope exp(-t/w). Each attempt is independent of prior draws.
template<typename Rng>
inline double rgig(Rng& rng, double lambda, double chi, double psi) {
  if (!gig_detail::valid(lambda,chi,psi)) return special::kNaN;
  const auto k = gig_detail::kernel(lambda,chi,psi);
  const auto l = k.side(true).width(), r = k.side(false).width();
  for (int i=0; i<1000; ++i) {
    const bool left = rng.runif(0.,1.) < l/(l+r);
    const bool tail = rng.runif(0.,1.) < 1/(1+std::exp(1.));
    const double u = rng.runif(0.,1.);
    const double v = tail ? 1-std::log1p(-u) : u;
    const auto d = v*(left ? l : r);
    if (std::log(rng.runif(0.,1.)) <= (tail ? v : 0)-k.side(left).drop(d))
      return gig_detail::from_offset(k,left ? -d : d,lambda,chi,psi);
  }
  return special::kNaN;
}

} } // namespace cppunivariate::distributions
