// Joint observed-information correction through eta = 0.
#pragma once

#include "../../core/libm.hpp"
#include "dpqr.hpp"
#include "result.hpp"
#include "../st/local_accuracy.hpp"
#include <algorithm>
#include <array>
#include <cmath>

namespace cppunivariate {
namespace qgauss_profile {

inline local_accuracy::Jet log_mode(const local_accuracy::Jet& eta) {
  constexpr double normal = -0.91893853320467274178;
  // The bounded and Student log constants sum to twice the normal one.
  if (std::abs(eta.v) <= 1./32)
    return normal + local_accuracy::half_gamma_correction(2*eta);
  if (eta.v < 0) return 2*normal - st_accuracy::mode(-1/eta);
  return st_accuracy::mode(1/eta);
}

// The jet for log(1+u)/u includes both derivatives at u = 0.
inline local_accuracy::Jet kernel(const local_accuracy::Jet& z, const local_accuracy::Jet& eta) {
  const auto q = z*z;
  const auto u = eta*q;
  if (std::abs(u.v) <= .125) {
    local_accuracy::Jet ratio = 1./23;
    for (int k = 22; k > 0; --k) ratio = 1./k - u*ratio;
    return .5*(1+eta)*q*ratio;
  }
  if (eta.v > 0 && (!std::isfinite(u.v) || u.v > 1e100))
    return .5*(1+1/eta)*local_accuracy::softplus(
        local_accuracy::log(eta) + 2*local_accuracy::log(local_accuracy::abs(z)));
  return .5*(1+eta)*local_accuracy::log1p(u)/eta;
}

inline double likelihood(span x, const QgaussResult& r) {
  double sum = 0, carry = 0;
  for (double v : x) {
    const double term = distributions::dqgauss(v, r.mu, r.sigma, r.eta, true);
    if (!std::isfinite(term)) return term;
    local_accuracy::accumulate(sum, carry, term);
  }
  return sum + carry;
}

// A conditional optimum is only a nomination for a joint optimum. Require
// positive information in the free coordinates and quadratic convergence.
// Normalize location and scale around the nomination to avoid a large offset.
inline bool refine(span x, double mu, double sigma, double tol, int maxit, QgaussResult& r) {
  const double center = r.mu, unit = r.sigma;
  const bool bounded_above = std::isnan(mu) && std::isnan(sigma);
  const bool logarithmic = r.eta > 2;
  std::array<double,4> p{{0, 0, logarithmic ? std::log(r.eta) : r.eta, 0}};
  const auto objective = [&](const std::array<local_accuracy::Jet,4>& a) {
    const auto eta = logarithmic ? local_accuracy::exp(a[2]) : a[2];
    if (!(eta.v > -1) || (bounded_above && eta.v > 1))
      return local_accuracy::Jet(NAN);
    const auto scale = local_accuracy::exp(a[1]);
    local_accuracy::JetSum loss(x.size()*(a[1] - log_mode(eta)));
    for (double v : x)
      loss.add(kernel((special::scaled_difference(v, center, unit)-a[0])/scale, eta));
    return loss.value();
  };
  const auto error = [&](const std::array<double,4>& a, const std::array<double,4>& step) {
    const double m = std::abs(step[0])/std::max(std::exp(a[1]), std::abs(center/unit+a[0]));
    const double e = std::abs(step[2])/(logarithmic ? 1. : std::max(1., std::abs(a[2])));
    return std::max({m, std::abs(step[1]), e});
  };
  if (!local_accuracy::subset(p, {{std::isnan(mu), std::isnan(sigma), true, false}},
                              tol, maxit, objective, error, r.stop_detail)) return false;
  r.mu = std::isnan(mu) ? libm::fma(unit, p[0], center) : mu;
  r.sigma = std::isnan(sigma) ? unit*std::exp(p[1]) : sigma;
  r.eta = logarithmic ? std::exp(p[2]) : p[2];
  r.logLik = likelihood(x, r);
  r.restricted = 0;
  r.maximizers = {};
  r.certified = r.singleton_proved = false;
  return std::isfinite(r.logLik) && (!bounded_above || r.eta < 1);
}

}  // namespace qgauss_profile
}  // namespace cppunivariate
