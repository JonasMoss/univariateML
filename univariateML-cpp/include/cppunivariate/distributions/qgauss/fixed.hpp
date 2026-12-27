// Conditional q-Gaussian likelihood at fixed signed inverse degrees of freedom.
#pragma once
#include "result.hpp"
#include "dpqr.hpp"
#include "../lst/mle.hpp"
#include "../norm/mle.hpp"
#include "../unif/mle.hpp"
#include "../../core/precision.hpp"
#include "../../core/work_budget.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace cppunivariate {
namespace qgauss_fixed_detail {

inline QgaussResult stop(double eta, QgaussStatus status, int iterations = 0) {
  QgaussResult r{NAN, NAN, eta, NAN, iterations, status};
  if (status == QgaussStatus::Unbounded || status == QgaussStatus::SingularEndpoint)
    r.logLik = r.stop_detail.loglik_lower = r.stop_detail.loglik_upper = INFINITY;
  if (status == QgaussStatus::OutsideSupport) r.logLik = -INFINITY;
  return r;
}

// An infinite endpoint cannot compensate for a support violation elsewhere.
// Use exactly the public coordinates.
inline QgaussResult evaluate(span x, double mu, double sigma, double eta,
                             int iterations = 0, bool all_held = false) {
  if (!std::isfinite(mu) || !(sigma > 0 && std::isfinite(sigma)))
    return stop(eta, QgaussStatus::NumericalFailure, iterations);
  ExtendedReal sum = 0;
  bool singular = false;
  for (double v : x) {
    const double term = distributions::dqgauss(v, mu, sigma, eta, true);
    if (!std::isfinite(term)) {
      if (all_held && eta < 0 && term == -INFINITY)
        return stop(eta, QgaussStatus::OutsideSupport);
      if (all_held && eta < -1 && term == INFINITY) singular = true;
      else return stop(eta, QgaussStatus::NumericalFailure, iterations);
    } else sum += term;
  }
  if (singular) return stop(eta, QgaussStatus::SingularEndpoint);
  if (!std::isfinite(static_cast<double>(sum)))
    return stop(eta, QgaussStatus::NumericalFailure, iterations);
  return {mu, sigma, eta, static_cast<double>(sum), iterations, QgaussStatus::Ok};
}

// Least binary64 radius covering x about the returned center. TwoSum
// recovers the direction of the subtraction's rounding error.
inline double radius(double x, double center) {
  const double d = x - center;
  if (!std::isfinite(d)) return INFINITY;
  const double tail = norm_detail::residual_error(x, center, d);
  return (d > 0 ? tail > 0 : tail < 0) ?
      std::nextafter(std::abs(d), INFINITY) : std::abs(d);
}

inline QgaussResult uniform(span x, double lo, double hi, double mu, double sigma) {
  if (std::isnan(sigma)) {
    if (std::isnan(mu)) {
      const auto fit = unif_mle(x);
      if (fit.status == UnifStatus::Unbounded) return stop(-1, QgaussStatus::Unbounded);
      mu = interval_midpoint(fit.min, fit.max);
    }
    sigma = std::max(radius(lo, mu), radius(hi, mu));
    if (sigma == 0) return stop(-1, QgaussStatus::Unbounded);
    return evaluate(x, mu, sigma, -1);
  }
  const ExtendedReal lower = static_cast<ExtendedReal>(hi) - sigma;
  const ExtendedReal upper = static_cast<ExtendedReal>(lo) + sigma;
  if (upper < lower) return stop(-1, QgaussStatus::OutsideSupport);
  auto r = evaluate(x, interval_midpoint(lo, hi), sigma, -1);
  if (r.status != QgaussStatus::Ok || lower == upper) return r;
  Box set;
  set.axes[0] = interval(static_cast<double>(lower), static_cast<double>(upper), true, true);
  set.axes[0].range.lower_rounded = norm_detail::residual_error(hi, sigma, hi - sigma) != 0;
  set.axes[0].range.upper_rounded = norm_detail::residual_error(lo, -sigma, lo + sigma) != 0;
  set.axes[1] = fixed(sigma);
  set.axes[2] = fixed(-1);
  r.maximizers.dimension = 3;
  if (r.maximizers.add_box(set) != MaxsetStatus::Ok)
    return stop(-1, QgaussStatus::NumericalFailure);
  return r;
}

// Negative log likelihood in local inverse-affine increments (b,a):
// z' = (1+a)z + b, sigma' = sigma/(1+a), mu' = mu - sigma*b/(1+a).
// Each free block has positive curvature by strict concavity of log L.
// A hold simply fixes a or b to zero.
struct Curvature {
  ExtendedReal bb = 0, ba = 0, aa = 0;
  void add(ExtendedReal w, ExtendedReal z) {
    bb += w;
    ba += w * z;
    aa += w * z * z;
  }
  ExtendedReal det() const { return bb * aa - ba * ba; }
};

inline QgaussResult bounded(span x, double lo, double hi, double eta, double mu,
                            double sigma, double tol, int maxit) {
  const bool location = std::isnan(mu), scale = std::isnan(sigma);
  const ExtendedReal e = eta, k = std::sqrt(-e);
  const double center = location ? interval_midpoint(lo, hi) : mu;
  const ExtendedReal extent = std::max(static_cast<ExtendedReal>(hi) - center,
                                        static_cast<ExtendedReal>(center) - lo);
  if (scale && extent == 0) return stop(eta, QgaussStatus::Unbounded);
  ExtendedReal s = scale ? extent : sigma, shift = 0;
  if (!scale && !(k * (static_cast<ExtendedReal>(hi) / 2 - lo / 2) < s))
    return stop(eta, QgaussStatus::OutsideSupport);
  // Retain the exact midpoint even if it falls between two doubles.
  if (location) shift = ((static_cast<ExtendedReal>(hi) - center) +
                         (static_cast<ExtendedReal>(lo) - center)) / 2;
  const ExtendedReal rho = std::min(tol, 1e-10) / 4;
  const ExtendedReal n = x.size();
  for (int it = 0; it <= maxit; ++it) {
    ExtendedReal gb = 0, ga = -n, noise = n;
    Curvature h, lower;
    h.aa = n;
    lower.aa = n / ((1 + rho) * (1 + rho));
    for (double v : x) {
      const ExtendedReal z = ((static_cast<ExtendedReal>(v) - center) - shift) / s;
      const ExtendedReal q = 1 + e * z * z;
      if (!(q > 0)) return stop(eta, QgaussStatus::NumericalFailure, it);
      const ExtendedReal w = (1 + e) / q;
      gb += w * z;
      ga += w * z * z;
      h.add(w * (1 - e * z * z) / q, z);
      noise += w * (std::abs(z) + z * z) / q;
      // On the radius-rho ball each kernel curvature is least at the
      // smallest possible |z'|. Sum the rank-one Loewner lower bounds.
      const ExtendedReal t = std::max<ExtendedReal>(0, std::abs(z) - rho * (1 + std::abs(z)));
      const ExtendedReal d = 1 + e * t * t;
      lower.add((1 + e) * (1 - e * t * t) / (d * d), z);
    }
    if (!location) gb = 0;
    if (!scale) ga = 0;
    const ExtendedReal db = !location ? 0 : !scale ? -gb / h.bb :
        (h.ba * ga - h.aa * gb) / h.det();
    const ExtendedReal da = !scale ? 0 : !location ? -ga / h.aa :
        (h.ba * gb - h.bb * ga) / h.det();
    const ExtendedReal lambda = !location ? lower.aa : !scale ? lower.bb :
        lower.det() / (lower.bb + lower.aa);
    // If every feasible outward radial derivative is positive at rho,
    // the unique minimum lies inside the ball. Conversion back to public
    // coordinates costs at most rho/(1-rho) fitted scales per coefficient.
    const ExtendedReal roundoff = 8 * std::numeric_limits<ExtendedReal>::epsilon() * noise;
    if (std::hypot(gb, ga) + roundoff < lambda * rho &&
        std::max(std::abs(db), std::abs(da)) <= std::min<ExtendedReal>(rho, 1e-14))
      return evaluate(x, static_cast<double>(center + shift), static_cast<double>(s), eta, it);
    if (!(std::isfinite(db) && std::isfinite(da)))
      return stop(eta, QgaussStatus::NumericalFailure, it);
    if (it == maxit) break;
    // All terms are negative logs of affine slacks. If their largest
    // fractional decrease is D, directional curvature at t is at most
    // H(0)/(1-tD)^2. Integration gives a descending step 1/(1+D).
    // The fractional decreases are monotone in z, so use the extremes.
    ExtendedReal decrease = std::max<ExtendedReal>(0, -da);
    for (double v : {lo, hi}) {
      const ExtendedReal z = ((static_cast<ExtendedReal>(v) - center) - shift) / s;
      const ExtendedReal delta = k * (db + da * z);
      decrease = std::max(decrease, delta > 0 ? delta / (1 - k * z) : -delta / (1 + k * z));
    }
    const ExtendedReal step = 1 / (1 + decrease);
    s /= 1 + step * da;
    shift -= s * step * db;
  }
  return stop(eta, QgaussStatus::IterationFailure, maxit);
}

}  // namespace qgauss_fixed_detail
}  // namespace cppunivariate
