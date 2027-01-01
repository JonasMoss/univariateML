// Conditional q-Gaussian likelihood at fixed signed inverse degrees of freedom.
#pragma once
#include "../../core/libm.hpp"
#include "result.hpp"
#include "dpqr.hpp"
#include "../lst/mle.hpp"
#include "../norm/mle.hpp"
#include "../unif/mle.hpp"
#include "../../core/precision.hpp"
#include "../../core/work_budget.hpp"
#include <algorithm>
#include <array>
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

inline QgaussResult uniform(span x, double lo, double hi, double mu, double sigma, double tol) {
  if (std::isnan(sigma)) {
    const bool centered = std::isnan(mu);
    if (centered) {
      const auto fit = unif_mle(x);
      if (fit.status == UnifStatus::Unbounded) return stop(-1, QgaussStatus::Unbounded);
      mu = interval_midpoint(fit.min, fit.max);
    }
    sigma = std::max(radius(lo, mu), radius(hi, mu));
    if (sigma == 0) return stop(-1, QgaussStatus::Unbounded);
    // Near ties, rounding the midpoint to a sample endpoint may require
    // a much wider interval. Never certify that widened scale.
    const auto half = static_cast<ExtendedReal>(hi) / 2 - static_cast<ExtendedReal>(lo) / 2;
    if (centered && sigma - half > tol * half) return stop(-1, QgaussStatus::NumericalFailure);
    return evaluate(x, mu, sigma, -1);
  }
  // Compare the exact ends even when both round to the same location.
  const auto lower = special::compensated_log::sum(hi, -sigma);
  const auto upper = special::compensated_log::sum(lo, sigma);
  if (upper.high < lower.high || (upper.high == lower.high && upper.low < lower.low))
    return stop(-1, QgaussStatus::OutsideSupport);
  auto r = evaluate(x, interval_midpoint(lo, hi), sigma, -1);
  if (r.status != QgaussStatus::Ok || (lower.high == upper.high && lower.low == upper.low)) return r;
  Box set;
  set.axes[0] = interval(lower.high, upper.high, true, true);
  set.axes[0].range.lower_rounded = lower.low != 0;
  set.axes[0].range.upper_rounded = upper.low != 0;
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

// Equal-exponent scale-zero path at a held location or a largest atom.
// The shape coordinate in the shared Student collapse path is df.
inline QgaussResult collapse(span x, double mu, double eta) {
  const double df = 1 / eta;
  ExtendedReal ll = x.size() * qgauss_log_mode(eta);
  ExtendedReal magnitude = std::abs(ll);
  for (double v : x) if (v != mu) {
    const ExtendedReal term = (1 + df) * (special::log_abs_difference(v, mu) + .5 * std::log(eta));
    ll -= term;
    magnitude += std::abs(term);
  }
  auto r = stop(eta, QgaussStatus::ScaleBoundary);
  r.logLik = r.stop_detail.limit_loglik = static_cast<double>(ll);
  r.stop_detail.limit_model = StopModel::TCollapsePath;
  r.stop_detail.limit_coef = {mu, df};
  const double margin = 32 * std::numeric_limits<double>::epsilon() *
      (1 + x.size()) * (1 + magnitude);
  r.stop_detail.loglik_lower = r.logLik - margin;
  r.stop_detail.loglik_upper = r.logLik + margin;
  return r;
}

// For k exact matches the sign at zero is sign(delta). For all nonzero
// residuals of size r the unique scale is r sqrt(delta/n). Monotonicity
// in each |residual| therefore supplies both ends of the root bracket.
inline QgaussResult student_scale(span x, double eta, double mu, double tol, int maxit) {
  ExtendedReal lo = INFINITY, hi = 0;
  std::size_t k = 0;
  for (double v : x) {
    if (v == mu) { ++k; continue; }
    const auto d = std::abs(static_cast<ExtendedReal>(v) - mu);
    lo = std::min(lo, d);
    hi = std::max(hi, d);
  }
  const double delta = libm::fma(-eta, static_cast<double>(k), static_cast<double>(x.size() - k));
  if (delta < 0) return stop(eta, QgaussStatus::Unbounded);
  if (delta == 0) return collapse(x, mu, eta);
  const ExtendedReal factor = std::sqrt(static_cast<ExtendedReal>(delta) / x.size());
  lo *= factor;
  hi *= factor;
  if (!(lo > 0 && std::isfinite(hi))) return stop(eta, QgaussStatus::NumericalFailure);
  // Use the complement of the ordinary score near collapse. This retains
  // the sign even when a separately rounded reciprocal df would erase it.
  const bool complement = eta >= .25 || delta < .25 * (x.size() - k);
  const ExtendedReal e = eta;
  const auto score = [&](ExtendedReal s) {
    ExtendedReal g = complement ? delta : -static_cast<ExtendedReal>(k);
    for (double v : x) if (v != mu) {
      const ExtendedReal z = (static_cast<ExtendedReal>(v) - mu) / s;
      if (complement) g -= (1 + e) / (1 + e * z * z);
      else {
        const ExtendedReal t = std::abs(z) > 1 ? 1 / z : z;
        g += std::abs(z) > 1 ? (1 - t * t) / (e + t * t) : (t * t - 1) / (1 + e * t * t);
      }
    }
    return g;
  };
  int it = 0;
  const double goal = std::min(.25 * tol, 1e-14);
  while (it < maxit && hi - lo > goal * lo) {
    const auto mid = std::sqrt(lo) * std::sqrt(hi);
    if (!(lo < mid && mid < hi)) break;
    ++it;
    if (score(mid) > 0) lo = mid;
    else hi = mid;
  }
  if (hi - lo > .5 * tol * lo) return stop(eta, QgaussStatus::IterationFailure, it);
  const double s = static_cast<double>(lo + (hi - lo) / 2);
  if (lo != hi && !(score(s * (1 - .75 * tol)) > 0 && score(s * (1 + .75 * tol)) < 0))
    return stop(eta, QgaussStatus::NumericalFailure, it);
  return evaluate(x, mu, s, eta, it);
}

inline QgaussResult two_locations(span x, double left, double right, double sigma, double eta) {
  if (!(left < right)) return stop(eta, QgaussStatus::NumericalFailure);
  auto r = evaluate(x, left, sigma, eta);
  Point points[2];
  points[0].estimate.values = {left, sigma, eta};
  points[1].estimate.values = {right, sigma, eta};
  r.maximizers.dimension = 3;
  r.maximizers.arbitrary_choice = true;
  if (r.maximizers.add_points({points, 2}) != MaxsetStatus::Ok)
    return stop(eta, QgaussStatus::NumericalFailure);
  return r;
}

// Sign of w*(h+t)^2 - s^2 near coalescence. Split the square and each
// product by FMA, then accumulate all 3*4+2 terms without truncation.
inline double pair_discriminant(double h, double t, double w, double s) {
  std::array<double,14> expansion{};
  std::size_t length = 0;
  const auto add = [&](double term) {
    for (std::size_t i = 0; i < length; ++i) {
      const double sum = term + expansion[i];
      expansion[i] = special::addition_residual(term, expansion[i], sum);
      term = sum;
    }
    expansion[length++] = term;
  };
  const auto product = [&](double a, double b) {
    const double p = a*b;
    add(p);
    add(libm::fma(a,b,-p));
  };
  const auto triple = [&](double a, double b) {
    const double p = a*b;
    product(w,p);
    product(w,libm::fma(a,b,-p));
  };
  product(-s,s);
  triple(h,h);
  triple(2*h,t);
  triple(t,t);
  double value = 0;
  for (double term : expansion) value += term;
  return value;
}

// For equal masses at lo and hi with scale held, minimizing the product
// ((mu-lo)^2+a^2)((mu-hi)^2+a^2), a^2=sigma^2/eta, suffices. In centered
// coordinates the two off-center maxima coalesce at a = half-range.
inline QgaussResult pair_locations(span x, double lo, double hi, double eta, double sigma) {
  // Scale the half-range and sigma separately so even a subnormal eta
  // can be compared without rounding a square root onto the transition.
  const bool halve = !std::isfinite(hi-lo);
  const auto width = halve ? special::compensated_log::sum(hi/2,-lo/2) :
                             special::compensated_log::sum(hi,-lo);
  int ed, es;
  const double d = std::frexp(width.high,&ed), s = std::frexp(sigma,&es);
  const int k = ed + int(halve) - 1;
  const double w = std::ldexp(eta,2*(k-es));
  const double center = interval_midpoint(lo,hi);
  if (w < .125) return evaluate(x,center,sigma,eta);
  if (w <= 8) {
    double t = std::ldexp(width.low,-ed);
    // A nonzero w*d^2 - s^2 is at least 2^-161 in magnitude. Smaller
    // tails matter only at equality, where a positive tail this small
    // splits the modes by less than one location spacing.
    if (std::abs(t) < 0x1p-200) t = 0;
    const double disc = pair_discriminant(d,t,w,s);
    if (disc == 0 && t == 0 && width.low > 0)
      return stop(eta,QgaussStatus::NumericalFailure);
    if (disc <= 0) return evaluate(x,center,sigma,eta);
    const double offset = std::ldexp(std::sqrt(disc/w),k);
    return two_locations(x,center-offset,center+offset,sigma,eta);
  }
  // Well separated modes are most accurately measured from the data.
  const ExtendedReal h = static_cast<ExtendedReal>(hi) / 2 - static_cast<ExtendedReal>(lo) / 2;
  const ExtendedReal a = sigma / std::sqrt(static_cast<ExtendedReal>(eta));
  const ExtendedReal z = std::sqrt(h - a) * std::sqrt(h + a);
  const ExtendedReal gap = a * (a / (h + z));
  const double left = static_cast<double>(lo + gap), right = static_cast<double>(hi - gap);
  return two_locations(x, left, right, sigma, eta);
}

// A location root isolated by lst still needs a public-coordinate check
// for the requested tolerance. The derivative of z/(1+eta*z^2) is least
// at eta*z^2=3. Bound it on the full local ball, including the coalescence.
inline QgaussResult refine_location(span x, double mu, double sigma, double eta,
                                    double tol, int maxit) {
  const ExtendedReal rho = .5 * std::min(tol, 1e-10);
  const ExtendedReal e = eta;
  const auto curvature = [](ExtendedReal w) { return (1 - w) / (1 + w) / (1 + w); };
  ExtendedReal shift = 0;
  for (int it = 0; it <= maxit; ++it) {
    ExtendedReal g = 0, h = 0, lower = 0, mag = 0;
    for (double v : x) {
      const ExtendedReal z = (static_cast<ExtendedReal>(v) - mu) / sigma - shift;
      const ExtendedReal w = e * z * z, t = std::abs(z);
      g += z / (1 + w);
      mag += t / (1 + w);
      h += curvature(w);
      const ExtendedReal left = std::max<ExtendedReal>(0, t - rho);
      const ExtendedReal right = t + rho;
      lower += curvature(std::clamp<ExtendedReal>(3, e * left * left, e * right * right));
    }
    if (!(h > 0)) break;
    if (std::abs(g) + 8 * std::numeric_limits<ExtendedReal>::epsilon() * mag < rho * lower &&
        std::abs(g / h) < 1e-14)
      return evaluate(x, static_cast<double>(mu + shift * sigma), sigma, eta, it);
    shift += g / h;
    if (!std::isfinite(shift)) break;
  }
  return stop(eta, QgaussStatus::IterationFailure, maxit);
}

inline QgaussResult student_location(span x, double lo, double hi, double eta,
                                     double sigma, double tol, int maxit) {
  if (lo == hi) return evaluate(x, lo, sigma, eta);
  if (std::count(x.begin(), x.end(), lo) * 2 == static_cast<std::ptrdiff_t>(x.size()) &&
      std::count(x.begin(), x.end(), hi) * 2 == static_cast<std::ptrdiff_t>(x.size()))
    return pair_locations(x, lo, hi, eta, sigma);
  // Throughout this interval each term in the location score decreases.
  const ExtendedReal width = static_cast<ExtendedReal>(hi) - lo;
  if (std::sqrt(static_cast<ExtendedReal>(eta)) * width < sigma) {
    const auto fit = refine_location(x, norm_detail::moments(x).mean, sigma, eta, tol, maxit);
    if (fit.status == QgaussStatus::Ok) return fit;
  }
  const auto roots = t_location_detail::solve(x, sigma, 1 / eta, maxit);
  if (!roots.failure)
    return refine_location(x, roots.location, sigma, eta, tol, maxit);
  // With exactly two surviving maxima, verified reflection of the entire
  // sample proves equality. Both roots have to be separated from the
  // reflection center and accurate in the requested public coordinates.
  if (roots.failure == 2 && roots.detail.candidates.size() == 2) {
    const double center = interval_midpoint(lo, hi);
    std::vector<double> sorted(x.begin(), x.end());
    std::sort(sorted.begin(), sorted.end());
    if (t_symmetry_detail::symmetric({sorted.data(), sorted.size()}, center)) {
      const auto& c = roots.detail.candidates;
      const auto a = refine_location(x, c[0].coef[0], sigma, eta, tol, maxit);
      const auto b = refine_location(x, c[1].coef[0], sigma, eta, tol, maxit);
      const double gap = tol * std::max(sigma, std::abs(center));
      if (a.status == QgaussStatus::Ok && b.status == QgaussStatus::Ok &&
          std::min(a.mu, b.mu) < center - gap && std::max(a.mu, b.mu) > center + gap)
        return two_locations(x, std::min(a.mu, b.mu), std::max(a.mu, b.mu), sigma, eta);
    }
  }
  // Tied value bounds and exhausted interval comparisons need not discard
  // an accurate finite local solution. Keep the best refined candidate.
  auto best = stop(eta, roots.failure == 1 ? QgaussStatus::Budget :
                        roots.failure == 2 ? QgaussStatus::Unresolved : QgaussStatus::NumericalFailure);
  for (const auto& c : roots.detail.candidates) {
    const auto fit = refine_location(x, c.coef[0], sigma, eta, tol, maxit);
    if (fit.status == QgaussStatus::Ok &&
        (best.status != QgaussStatus::Ok || fit.logLik > best.logLik)) best = fit;
  }
  if (best.status == QgaussStatus::Ok) {
    best.certified = false;
    best.singleton_proved = false;
  } else {
    best.stop_detail = roots.detail;
    for (auto& c : best.stop_detail.candidates) {
      c.model = StopModel::None;
      c.coef[2] = eta;
    }
  }
  return best;
}

// At two atoms the two stationary equations imply that the standardized
// residuals have product -1. Their ratio then follows from the masses.
inline QgaussResult pair_joint(span x, double lo, double hi, double eta, double nlo) {
  const double nhi = x.size() - nlo;
  if (eta == 1 && nlo == nhi) {
    auto r = evaluate(x, interval_midpoint(lo, hi), hi / 2 - lo / 2, eta);
    if (!(lo < r.mu && r.mu < hi)) return stop(eta, QgaussStatus::NumericalFailure);
    Relation relation;
    relation.form = RelationForm::Semicircle;
    relation.anchors = {lo, hi};
    relation.axes[0] = interval(lo, hi, false, false);
    relation.axes[1] = interval(0, maxset_inf, false, false);
    relation.axes[2] = fixed(eta);
    r.maximizers.dimension = 3;
    if (r.maximizers.add_relation(relation) != MaxsetStatus::Ok)
      return stop(eta, QgaussStatus::NumericalFailure);
    return r;
  }
  const ExtendedReal a = libm::fma(-eta, nlo, nhi), b = libm::fma(-eta, nhi, nlo);
  const ExtendedReal half = static_cast<ExtendedReal>(hi) / 2 - static_cast<ExtendedReal>(lo) / 2;
  const double m = static_cast<double>(a <= b ? lo + half * (2 * a / (a + b)) :
                                                  hi - half * (2 * b / (a + b)));
  const double s = static_cast<double>(half * (2 * std::sqrt(a * b) / (a + b)));
  return evaluate(x, m, s, eta);
}

// lst's subunit reflection proof can return a pair of improving witnesses
// before solving at either one. Ascend from each witness by the Student
// EM update before asking the same Newton gate to verify local accuracy.
inline bool refine_joint(span x, double eta, double tol, int maxit, LstResult& trial) {
  if (eta > 1) {
    for (int it = 0; it < maxit; ++it) {
      const auto weight = [&](double v) {
        const ExtendedReal z = (static_cast<ExtendedReal>(v) - trial.mu) / trial.sigma;
        return (1 + eta) / (1 + eta * z * z);
      };
      ExtendedReal sw = 0, sx = 0;
      for (double v : x) {
        const auto w = weight(v);
        sw += w;
        sx += w * (static_cast<ExtendedReal>(v) - trial.mu);
      }
      const auto mu = trial.mu + sx / sw;
      ExtendedReal ss = 0;
      for (double v : x) ss += weight(v) * (v - mu) * (v - mu);
      const auto scale = std::sqrt(ss / x.size());
      if (!(std::isfinite(mu) && std::isfinite(scale) && scale > 0)) return false;
      const auto update = std::max(std::abs(sx / sw), std::abs(scale - trial.sigma)) / scale;
      trial.mu = static_cast<double>(mu);
      trial.sigma = static_cast<double>(scale);
      trial.iterations = it + 1;
      if (update < 1e-6) break;
    }
  }
  return t_local_accuracy::refine(trial, x, NAN, NAN, trial.df, tol, maxit, false, trial.df);
}

// Strict mass and df below one. At fixed m the scale score has one
// positive root, increasing in every squared residual. Work in units of
// the nominee's scale, with its location at zero. For D=s^2+eta*(m-x)^2,
// the derivative of the profile loss divided by 1+eta is G=sum (m-x)/D.
// Implicit differentiation of the scale score gives
//   G' = sum (s^2-eta*(m-x)^2)/D^2 - 2*s^2*B^2/C,
//   B = sum (m-x)/D^2, C = sum (m-x)^2/D^2.
// Intervals use the same practical arithmetic margins as lst.
struct SubunitProfile {
  struct Bounds {
    t_cert_detail::I score = t_cert_detail::bad(), slope = t_cert_detail::bad();
    t_cert_detail::I value = t_cert_detail::bad();
  };
  double eta;
  int maxit;
  std::vector<t_cert_detail::I> data, squares;

  // Bracket the two extreme scale roots independently. A zero lower
  // bracket is harmless. Split the location box before dividing by it.
  double scale_squared(bool upper, double high) const {
    double low = 0;
    for (int it = 0; it < maxit && high - low > 1e-8 * low; ++it) {
      const double mid = low / 2 + high / 2;
      if (!(mid > low && mid < high)) break;
      ExtendedReal g = 0;
      for (auto q : squares) {
        const ExtendedReal v = upper ? q.hi : q.lo;
        g += (mid - v) / (mid + eta * v);
      }
      const double fuzz = t_cert_detail::eps * squares.size() * (1 + squares.size());
      if (g < -fuzz) low = mid;
      else if (g > fuzz) high = mid;
      else break;
    }
    return upper ? high : low;
  }

  Bounds bounds(t_cert_detail::I m, bool nominee = false) {
    namespace tc = t_cert_detail;
    squares.clear();
    double high = 0;
    for (auto x : data) {
      auto q = sq(m - x);
      if (!q.valid()) return {};
      q.lo = std::max(0., q.lo);
      high = std::max(high, q.hi);
      squares.push_back(q);
    }
    const tc::I s = nominee ? tc::I(1) :
        tc::I(scale_squared(false, high), scale_squared(true, high));
    if (!(s.valid() && s.lo > 0)) return {};
    tc::Sum score, a, b, c, loss;
    for (std::size_t i = 0; i < data.size(); ++i) {
      const auto d = s + squares[i] * eta, r = m - data[i];
      const auto d2 = sq(d);
      if (!(d2.valid() && d2.lo > 0)) return {};
      score.add(r / d);
      a.add((s - eta * squares[i]) / d2);
      b.add(r / d2);
      c.add(squares[i] / d2);
      loss.add(log(d));
    }
    // Twice eta times the log likelihood, up to a common additive term.
    return {score.get(), a.get() - 2 * s * sq(b.get()) / c.get(),
            data.size() * log(s) - (1 + tc::I(eta)) * loss.get()};
  }
};

inline void certify_subunit(span x, span sorted, QgaussResult& r, int maxit) {
  namespace tc = t_cert_detail;
  SubunitProfile profile{r.eta, maxit, {}, {}};
  for (double v : sorted) {
    const auto z = (tc::I(v) - r.mu) / r.sigma;
    if (!z.valid()) return;
    profile.data.push_back(z);
  }
  const auto nominee = profile.bounds(0, true);
  if (!nominee.value.valid()) return;
  double left = profile.data.front().lo, right = profile.data.back().hi;
  const double center = interval_midpoint(sorted[0], sorted[sorted.size() - 1]);
  const auto middle = (tc::I(center) - r.mu) / r.sigma;
  const bool reflect = middle.valid() && (middle.hi < -.1 || middle.lo > .1) &&
                       t_symmetry_detail::symmetric(sorted, center);
  if (reflect) {
    if (center < r.mu) left = middle.lo;
    else right = middle.hi;
  }
  // A neighborhood containing the accurate nomination has exactly one
  // profile root if G changes sign there and G' stays positive.
  double radius = .05;
  auto budget = certificate_budget(maxit);
  while (true) {
    if (budget < 3 || radius < 1e-8) return;
    budget -= 3;
    const auto slope = profile.bounds({-radius, radius}).slope;
    if (slope.valid() && slope.lo > 0) {
      const auto a = profile.bounds(-radius).score, b = profile.bounds(radius).score;
      if (!(a.valid() && b.valid() && a.hi < 0 && b.lo > 0)) return;
      break;
    }
    radius /= 2;
  }
  std::vector<tc::I> pending;
  if (left < -radius) pending.emplace_back(left, -radius);
  if (right > radius) pending.emplace_back(radius, right);
  while (!pending.empty()) {
    if (--budget < 0) return;
    const auto box = pending.back();
    pending.pop_back();
    const auto bounds = profile.bounds(box);
    if (bounds.score.valid() && (bounds.score.hi < 0 || bounds.score.lo > 0)) continue;
    if (bounds.slope.valid() && bounds.slope.hi < 0) continue;
    if (bounds.value.valid() && bounds.value.hi < nominee.value.lo) continue;
    const double mid = box.mid();
    if (box.hi - box.lo <= tc::eps * std::max(1., box.mag())) return;
    pending.emplace_back(box.lo, mid);
    pending.emplace_back(mid, box.hi);
  }
  if (reflect) {
    const double other = center + (center - r.mu);
    auto pair = two_locations(x, std::min(r.mu, other), std::max(r.mu, other), r.sigma, r.eta);
    if (pair.status != QgaussStatus::Ok) return;
    pair.iterations = r.iterations;
    r = pair;
  } else r.certified = r.singleton_proved = true;
}

inline QgaussResult student_joint(span x, double lo, double hi, double eta, double tol, int maxit) {
  if (lo == hi) return stop(eta, QgaussStatus::Unbounded);
  std::vector<double> y(x.begin(), x.end());
  std::sort(y.begin(), y.end());
  std::size_t largest = 0, nlo = 0;
  double atom = NAN;
  for (std::size_t i = 0, j; i < y.size(); i = j) {
    j = i + 1;
    while (j < y.size() && y[j] == y[i]) ++j;
    if (i == 0) nlo = j;
    if (j - i > largest) { largest = j - i; atom = y[i]; }
  }
  // A rounded 1/eta can turn strict mass into equality. Decide collapse
  // directly on the held binary64 eta before invoking lst.
  const double delta = libm::fma(-eta, static_cast<double>(largest),
                                static_cast<double>(x.size() - largest));
  if (delta < 0) return stop(eta, QgaussStatus::Unbounded);
  const bool pair = y[nlo] == hi;
  if (delta == 0 && eta <= 1 && !(pair && eta == 1)) return collapse(x, atom, eta);
  if (pair) return pair_joint(x, lo, hi, eta, nlo);
  if (!std::isfinite(1 / eta)) {
    // At the normal fit sum(z^2)=n, so the perturbation in each mean
    // score is O(n*eta), below binary64 resolution even for size_t n.
    const auto normal = norm_mle(x);
    return evaluate(x, normal.mean, normal.sd, eta);
  }
  auto fit = lst_mle_fixed_df(x, 1 / eta, tol, maxit);
  if (fit.status != LstStatus::Ok) {
    // Near a collapse EM can converge too slowly. Its last iterate is
    // still a nomination for the local Newton accuracy test.
    for (const auto& c : fit.stop_detail.candidates) {
      if (c.coef.size() != 3 || c.model != StopModel::Lst) continue;
      LstResult trial{c.coef[0], c.coef[1], 1 / eta, NAN, fit.iterations, LstStatus::Ok};
      if (refine_joint(x, eta, tol, maxit, trial) &&
          (fit.status != LstStatus::Ok || trial.logLik > fit.logLik)) {
        fit.mu = trial.mu;
        fit.sigma = trial.sigma;
        fit.logLik = trial.logLik;
        fit.iterations = trial.iterations;
        fit.status = LstStatus::Ok;
        fit.certified = false;
      }
    }
  }
  if (fit.status != LstStatus::Ok) {
    const auto status = fit.status == LstStatus::IterationFailure ?
        QgaussStatus::IterationFailure : QgaussStatus::NumericalFailure;
    return stop(eta, status, fit.iterations);
  }
  auto r = evaluate(x, fit.mu, fit.sigma, eta, fit.iterations);
  r.certified = fit.certified;
  r.singleton_proved = eta <= 1;
  if (r.status == QgaussStatus::Ok && delta > 0 && eta > 1)
    certify_subunit(x, {y.data(), y.size()}, r, maxit);
  if (delta == 0 && eta > 1) {
    // With subunit df a finite maximizer may beat the zero-scale face.
    // Never return a local fit already dominated by an equality envelope.
    for (std::size_t i = 0, j; i < y.size(); i = j) {
      j = i + 1;
      while (j < y.size() && y[j] == y[i]) ++j;
      if (j - i == largest && r.logLik < collapse(x, y[i], eta).stop_detail.loglik_lower)
        return stop(eta, QgaussStatus::Unresolved, fit.iterations);
    }
  }
  return r;
}

}  // namespace qgauss_fixed_detail

// NaN marks a free nuisance coordinate. A fixed eta is never clipped, and
// none of the ordinary normal, uniform or Student members is an escape.
inline QgaussResult qgauss_fixed(span x, double eta, double mu, double sigma,
                                  double tol, int maxit) {
  namespace cond = qgauss_fixed_detail;
  const bool location = std::isnan(mu), scale = std::isnan(sigma);
  if (!std::isfinite(eta) || (!location && !std::isfinite(mu)) ||
      (!scale && !(sigma > 0 && std::isfinite(sigma))) ||
      ((location || scale) && !(tol > 0 && std::isfinite(tol) && maxit > 0)))
    return cond::stop(eta, QgaussStatus::InvalidArgument);
  if (x.empty()) return cond::stop(eta, QgaussStatus::InvalidInput);
  double lo = x[0], hi = x[0];
  for (double v : x) {
    if (!std::isfinite(v)) return cond::stop(eta, QgaussStatus::InvalidInput);
    lo = std::min(lo, v);
    hi = std::max(hi, v);
  }
  if (!location && !scale) return cond::evaluate(x, mu, sigma, eta, 0, true);
  if (eta < -1) {
    if (scale) return cond::stop(eta, QgaussStatus::Unbounded);
    const auto half = static_cast<ExtendedReal>(hi) / 2 - static_cast<ExtendedReal>(lo) / 2;
    const auto width = sigma / std::sqrt(-static_cast<ExtendedReal>(eta));
    if (half > width) return cond::stop(eta, QgaussStatus::OutsideSupport);
    return cond::stop(eta, half < width ? QgaussStatus::Unbounded : QgaussStatus::SingularEndpoint);
  }
  maxit = static_cast<int>(solver_budget(maxit));
  auto r = [&]() {
    if (eta == -1) return cond::uniform(x, lo, hi, mu, sigma, tol);
    if (eta < 0) return cond::bounded(x, lo, hi, eta, mu, sigma, tol, maxit);
    if (eta == 0) {
      const auto fit = norm_mle(x, mu, sigma);
      if (fit.status == NormStatus::Unbounded) return cond::stop(eta, QgaussStatus::Unbounded);
      if (fit.status != NormStatus::Ok) return cond::stop(eta, QgaussStatus::NumericalFailure);
      return cond::evaluate(x, fit.mean, fit.sd, eta);
    }
    if (!location) return cond::student_scale(x, eta, mu, tol, maxit);
    if (!scale) return cond::student_location(x, lo, hi, eta, sigma, tol, maxit);
    return cond::student_joint(x, lo, hi, eta, tol, maxit);
  }();
  if (r.status == QgaussStatus::Ok && (tol < std::numeric_limits<double>::epsilon() ||
                                     (scale && r.sigma < std::numeric_limits<double>::min()))) {
    record_accuracy(r, tol, {r.mu, r.sigma, eta},
                    {location ? std::max(std::abs(r.mu), r.sigma) : 0, scale ? r.sigma : 0, 0});
    if (r.stop_detail.accuracy_stop != AccuracyStop::None ||
        (scale && coefficient_spacing(r.sigma, r.sigma) > tol))
      r.status = QgaussStatus::NumericalFailure;
  }
  return r;
}

}  // namespace cppunivariate
