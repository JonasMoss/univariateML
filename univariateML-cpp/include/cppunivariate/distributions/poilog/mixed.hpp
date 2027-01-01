// Common Poisson-mixture identities in the log-intensity coordinate.
// The small count tail is a comparison of two independent variables,
// log(rate) and log(Gamma(k+1,1)). See the Poisson-lognormal dossier.
#pragma once
#include "../../core/libm.hpp"
#include "../gig/kernel.hpp"
#include "../pois/dpqr.hpp"
#include <array>
#include <cmath>

namespace cppunivariate { namespace mixed_count {

typedef ExtendedReal Real;
constexpr Real half_log_two_pi = CPPUNIV_EXTENDED_LITERAL(
    .9189385332046727,.9189385332046727417803297364056176L);

struct Joint {
  // Offsets of the constrained mode relative to each marginal mode.
  Real dx, dy;
  // log gamma density at its mode, before dividing by n for a count pmf.
  static Real log_height(Real n) {
    return n<16 ? n*std::log(n)-n-libm::lgamma(n)
                : std::log(n)/2-half_log_two_pi-special::density_stirling_remainder(n);
  }
  Real log_pois(Real n) const {
    if (n==0) return -std::exp(dy);
    return log_height(n)-std::log(n)-gig_detail::Factor(std::log(n)).loss(dy);
  }
};

// Outward tail integral of log Gamma(n,1), divided by its endpoint
// height. For small n use the positive Erlang sums, never 1-CDF.
inline Real gamma_area(Real n, Real delta, bool left) {
  if (n<=128) {
    const Real z=std::exp(std::log(n)+delta);
    Real term=left ? 1/n : 1/z, total=term;
    for (int j=1; j<=512; ++j) {
      term*=left ? z/(n+j) : (n-j)/z;
      total+=term;
      if (term<=total*1e-19) break;
    }
    return total;
  }
  const gig_detail::Factor a(std::log(n)), b(-INFINITY);
  const gig_detail::Side side = left ? gig_detail::Side{b,a,0} : gig_detail::Side{a,b,0};
  return side.beyond(std::abs(delta)).mass();
}

// For independent X=log(rate), Y=log Gamma(n,1), split {X >= Y}
// at the maximizer t of f_X(t) f_Y(t). There are a rectangle and
// two triangles. All one-dimensional integrals are outward tails.
// If the modes have the other ordering, compute {X <= Y} instead.
template<class Mixing>
inline special::LogTails tails(double q, const Mixing& prior) {
  if (std::isnan(q)) return {NAN,NAN,false};
  if (q<0 || std::isinf(q)) return special::tails_from_log(-INFINITY,q<0);
  const Real n=std::floor(Real(q))+1;
  const auto post=prior.posterior(n);
  const auto& peak=post.peak;
  const bool lower=prior.mode()>std::log(n);
  const Real wx=std::abs(peak.dx), wy=std::abs(peak.dy);
  const auto X=[&](Real d){return prior.area(wx+d,lower);};
  const auto Y=[&](Real d){return gamma_area(n,(lower ? 1 : -1)*(wy+d),!lower);};
  const Real ax=X(0), ay=Y(0);
  // Dividing by the two widths first avoids forming tiny products.
  Real x=0, y=0;
  post.visit(lower,[&](Real d,Real w){ if (w>0) x+=w*(X(d)/ax); });
  post.visit(!lower,[&](Real d,Real w){ if (w>0) y+=w*(Y(d)/ay); });
  const Real lp=peak.log_pois(n)+std::log(n)-prior.loss(peak.dx)
      +std::log(ax/prior.normalizer())+std::log(ay)+std::log1p(x/ay+y/ax);
  return special::tails_from_log(lp,lower);
}

// P(no events) and a selected tail can be very close to one. Clamp
// positive log mass roundoff only, never a negative density or a NaN.
template<class Mixing>
inline Real log_mass(Real n, const Mixing& prior) {
  const auto post=prior.posterior(n);
  const Real lp=post.peak.log_pois(n)-prior.loss(post.peak.dx)
               +std::log(post.normalizer()/prior.normalizer());
  return lp>0 && lp<1e-14 ? 0 : lp;
}

} } // namespace cppunivariate::mixed_count
