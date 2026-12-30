#pragma once

#include "local_certificate.hpp"

namespace cppunivariate::fkml::proof {

inline bool matches(const V& bounds, const V& point, double tol) {
  if (!(bounds[1].l > 0)) return false;
  for (int i = 0; i < 4; ++i) {
    if (!bounds[i].valid() || !point[i].valid()) return false;
    if (point[i].l == bounds[i].l && point[i].h == bounds[i].h) continue;
    const double floor = i < 2 ? bounds[1].l : 1;
    const I allowance = I(tol) * std::max({floor, bounds[i].l, -bounds[i].h});
    if (!((bounds[i] - point[i]).mag() <= allowance.l)) return false;
  }
  return true;
}

// The endpoint log likelihood at the rounded parameters must agree
// with the enclosed optimum. No support-rounding allowance is used.
inline bool report_endpoint(span x, FitResult& fit, LocalProof& proof, const V& point,
                            const V& bounds, I optimum, I actual, double tol, int limit,
                            bool global) {
  if (!matches(bounds, point, tol) || !optimum.valid() || !actual.valid() ||
      fit.evaluations >= limit)
    return false;
  ++fit.evaluations;
  const auto ends = std::minmax_element(x.begin(), x.end());
  if (!holds_detail::within(*ends.first, point[0].l, point[1].l, point[2].l) ||
      !holds_detail::within(-*ends.second, -point[0].l, point[1].l, point[3].l)) return false;
  long double ll = 0;
  for (double y : x)
    ll += distributions::dfkml(y, point[0].l, point[1].l, point[2].l, point[3].l, true);
  const double reported = static_cast<double>(ll);
  const I allowance = I(1e-10) * std::max({1., optimum.l, -optimum.h});
  if (!((optimum - reported).mag() <= allowance.l &&
        (actual - reported).mag() <= allowance.l)) return false;
  proof = {bounds, optimum, actual};
  fit = {global ? FitStatus::certified : FitStatus::local, point[0].l, point[1].l,
         point[2].l, point[3].l, reported, fit.evaluations};
  return true;
}

// The span uniform is a strict local maximum even when other shapes
// compete. The extra global claim requires the tests in global_uniform.hpp
// or a restriction to the uniform subfamily.
inline bool span_uniform(span x, const Holds& h, FitResult& fit, double tol, int limit,
                         LocalProof& proof) {
  if (h.sigma || fit.a != 1 || fit.b != 1) return false;
  const auto ends = std::minmax_element(x.begin(), x.end());
  const double left = *ends.first, right = *ends.second;
  if (!(right > left)) return false;
  if (h.mu) {
    holds_detail::Sum delta;
    delta.add(*h.mu, 1);
    delta.add(*h.mu, 1);
    delta.add(-left, 1);
    delta.add(-right, 1);
    if (delta.sign() != 0) return false;
  }
  const I center = h.mu ? I(*h.mu) : I(left) * .5 + I(right) * .5;
  const I radius = I(right) * .5 - I(left) * .5;
  const double m = center.mid();
  const double s = std::max((I(m) - left).h, (I(right) - m).h);
  const I optimum = 0 - static_cast<double>(x.size()) * (log_interval(radius) + logtwo);
  const I actual = 0 - static_cast<double>(x.size()) * (log_positive(s) + logtwo);
  const bool global = (h.a && h.b) || global_uniform::wins(x);
  return report_endpoint(x, fit, proof, {m, s, 1, 1}, {center, radius, 1, 1},
                         optimum, actual, tol, limit, global);
}

// Reflect a right contact to the left. With k observations at the
// minimum, use z=(x-min)/reference, r=reference/sigma, t=(min-mu)/sigma.
// At contact t=-1. Holding either mu or sigma pins r as well.
inline bool single_contact(span x, const Holds& h, FitResult& fit, double tol, int limit,
                           LocalProof& proof, bool reflect) {
  const double sign = reflect ? -1 : 1;
  if ((reflect ? fit.b : fit.a) != 1) return false;
  const double b = reflect ? fit.a : fit.b;
  const bool held_b = (reflect ? h.a : h.b).has_value();
  const auto ends = std::minmax_element(x.begin(), x.end());
  const double low = reflect ? -*ends.second : *ends.first;
  const double center = sign * fit.mu;
  if (h.mu && h.sigma && !fit_detail::exact_sum(center, -fit.sigma, low)) return false;
  const I reference = h.mu && !h.sigma ? I(center) - low : I(fit.sigma);
  if (!(reference.l > 0)) return false;
  std::vector<I> rest;
  rest.reserve(x.size());
  for (double y : x)
    if (sign * y != low) rest.push_back((I(sign * y) - low) / reference);
  if (rest.empty()) return false;
  const int k = static_cast<int>(x.size() - rest.size());
  const std::array<bool, 4> fixed{true, h.mu || h.sigma, true, held_b || std::abs(b) == 1};
  const Contraction search{rest, fixed, {-1, 1, 1, b}, fit.evaluations, limit, k};
  LocalBox enclosure;
  if (!search.solve(enclosure) || fit.evaluations >= limit) return false;
  const V& root = enclosure.solution;
  ++fit.evaluations;
  const auto face = derivatives(rest, root, k);
  if (!face.valid()) return false;
  if (!held_b && fixed[3] && !((b * face.g[3]).l > 0)) return false;
  // Increasing the gap must lose in the smooth part. If location is held
  // then t=-r and increasing the gap decreases r. With both held the
  // gap is determined by the shape alone. See contact_fit.md.
  if (!h.mu && !(face.g[0].h < 0)) return false;
  if (h.mu && !h.sigma && !((face.g[1] - face.g[0]).l > 0)) return false;

  const I scale = fixed[1] ? reference : reference / root[1];
  const I location = h.mu ? I(center) : low + scale;
  double s = scale.mid();
  double m = h.mu ? center : low + s;
  if (!std::isfinite(m) || !(s > 0 && std::isfinite(s))) return false;
  if (!holds_detail::within(low, m, s, 1)) {
    if (!h.mu) m = std::nextafter(m, -INFINITY);
    else if (!h.sigma) s = std::nextafter(s, INFINITY);
    else return false;
  }
  V bounds{location, scale, 1, root[3]}, point{m, s, 1, root[3].mid()};
  if (!(s > 0 && std::isfinite(s) && std::isfinite(m)) ||
      !holds_detail::within(low, m, s, 1) || fit.evaluations >= limit) return false;
  // The reported location may be rounded into the support. For each
  // minimum 0 <= p <= gap/2 since Q' >= 2. Replace the face penalty
  // -log 2 by the enclosed log density at this possibly nonzero p.
  const I shift = (I(low) - m) / s, gap = 1 + shift;
  if (!(gap.h >= 0 && gap.h < 1)) return false;
  const I survival((1 - I(gap.h) * .5).l, 1);
  const I penalty = log_interval(1 + expi((point[3] - 1) * log_interval(survival)));
  ++fit.evaluations;
  const I constant = static_cast<double>(x.size()) * log_interval(reference);
  const I actual = derivatives(rest, {shift, reference / s, 1, point[3]}, k).ll
                   - constant + k * (logtwo - penalty);
  if (reflect) {
    bounds[0] = I(-location.h, -location.l);
    point[0] = -m;
    std::swap(bounds[2], bounds[3]);
    std::swap(point[2], point[3]);
  }
  // The value over the full parameter box can be much wider than the
  // profile gap near a second endpoint. Enclose the optimum between
  // the midpoint value and its tangent on the concave contact face.
  if (fit.evaluations >= limit) return false;
  ++fit.evaluations;
  const V mid{-1, root[1].mid(), 1, root[3].mid()};
  const auto at = derivatives(rest, mid, k);
  if (!at.valid()) return false;
  const I lower = at.ll - constant;
  I upper = lower;
  for (int i : {1, 3})
    if (!fixed[i]) upper = upper + at.g[i] * (root[i] - mid[i]);
  const I optimum(std::max(lower.l, (face.ll - constant).l),
                  std::min(upper.h, (face.ll - constant).h));
  return report_endpoint(x, fit, proof, point, bounds, optimum, actual, tol, limit, false);
}

}  // namespace cppunivariate::fkml::proof
