// An independent certificate for the all-free Student fit when the normal
// coordinates cannot resolve a narrow Cauchy maximum. See README.md.
#pragma once
#include "../../core/libm.hpp"
#include "certificate.hpp"
#include "../cauchy/dpqr.hpp"

namespace cppunivariate {
namespace t_wide_detail {

// A feasible mean log likelihood L forces every competitive fit to pay
// more than n log(4) in sum log(1 + ((x-m)/(2s))^2) if this test passes.
// Then every df > 1 loses strictly to a Cauchy at the same location.
inline bool excludes_larger_df(const std::vector<double>& sorted,
                               t_cert_detail::I mean_loglik) {
  if (!mean_loglik.valid()) return false;
  t_cert_detail::Sum evidence;
  const auto log_two = t_cert_detail::log(2.);
  for (std::size_t i = 0; i < sorted.size()/2; ++i) {
    const double lo = sorted[i], hi = sorted[sorted.size()-1-i];
    if (lo == hi) break;
    const double gap = special::log_abs_difference(hi, lo);
    const double error = t_cert_detail::eps * (1 + std::abs(gap));
    const auto term = t_cert_detail::I(gap-error, gap+error) + mean_loglik + 2*log_two;
    if (!term.valid()) return false;
    if (term.lo > 0) evidence.add(term);
  }
  const auto margin = evidence.get() - log_two*sorted.size();
  return margin.valid() && margin.lo > 0;
}

struct Endpoint {
  double mu = NAN, scale = NAN;
  t_cert_detail::I loglik = t_cert_detail::bad();
  int iterations = 0;
  bool excludes_larger = false;
};

// Newton in the unit disk, with both moments evaluated at the represented
// coefficients. Only the disk inclusion and the shape comparison accept.
inline Endpoint solve(span x, double tol, int maxit) {
  if (x.size() < 3 || maxit < 1 || !(tol > 0)) return {};
  std::vector<double> sorted(x.begin(), x.end());
  for (double v : sorted) if (!std::isfinite(v)) return {};
  std::sort(sorted.begin(), sorted.end());
  const std::size_t half = sorted.size()/2;
  // Strict half-mass gives existence and uniqueness of the Cauchy fit.
  const std::size_t threshold = sorted.size()-half;
  for (std::size_t i = threshold-1; i < sorted.size(); ++i)
    if (sorted[i] == sorted[i-(threshold-1)]) return {};

  double m = sorted[half];
  std::vector<double> distance;
  distance.reserve(x.size());
  for (double v : sorted) distance.push_back(std::abs(v-m));
  std::nth_element(distance.begin(), distance.begin()+half, distance.end());
  double s = distance[half];
  const double n = x.size(), radius = std::min(tol, 1e-10)/4;
  constexpr double err = t_cert_detail::eps;
  for (int it = 1; it <= maxit; ++it) {
    if (!std::isfinite(m) || !(s > 0 && std::isfinite(s))) return {};
    t_cert_detail::Sum re, im, re2, im2;
    for (double v : sorted) {
      // u = (z-i)/(z+i). Use reciprocal residuals outside [-1,1] so
      // even a ratio that overflows has a well-resolved direction.
      const double z = special::scaled_difference(v, m, s);
      const bool far = std::abs(z) > 1;
      const double q = far ? 1/z : z, den = 1+q*q;
      const double a = (far ? 1-q*q : q*q-1)/den, b = -2*q/den;
      const double c = a*a-b*b, d = 2*a*b;
      re.add({a-err,a+err}); im.add({b-err,b+err});
      re2.add({c-err,c+err}); im2.add({d-err,d+err});
    }
    const auto A = re.get(), B = im.get(), C = re2.get(), D = im2.get();
    const double first = std::hypot(A.mag(), B.mag());
    const double second = std::hypot(C.mag(), D.mag());
    if (first + radius*second < n*radius*(1-err-2*radius/(1-radius))) {
      t_cert_detail::Sum likelihood;
      for (double v : sorted) {
        const double term = distributions::dcauchy(v,m,s,true);
        const double allowance = err*(1 + std::abs(term) + std::abs(std::log(s)));
        likelihood.add({term-allowance,term+allowance});
      }
      const auto ll = likelihood.get();
      if (!ll.valid()) return {};
      return {m,s,ll,it,excludes_larger_df(sorted, ll/n)};
    }
    // Solve n*w - V*conj(w) = U. The tangent displacement is 2*i*s*w.
    const double a = A.mid(), b = B.mid(), c = C.mid(), d = D.mid();
    const double det = n*n-c*c-d*d;
    if (!(det > 0)) return {};
    const double dm = -2*((n-c)*b+d*a)/det, ds = 2*((n+c)*a+d*b)/det;
    const double step = .5/std::max(.5,std::abs(dm)+std::abs(ds));
    const double next_m = libm::fma(s,step*dm,m), next_s = s*(1+step*ds);
    if (next_m == m && next_s == s) return {};
    m = next_m;
    s = next_s;
  }
  return {};
}

} // namespace t_wide_detail
} // namespace cppunivariate
