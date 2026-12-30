#pragma once

#include "derivatives.hpp"
#include "restricted.hpp"

namespace cppunivariate::fkml::proof {

// Numerical inverse of the central Hessian. Only the interval norm and
// inclusion below justify a result, so this inverse can be approximate.
inline bool precondition(const M& h, M& c) {
  double w[4][8]{};
  for (int i = 0; i < 4; ++i) {
    for (int j = 0; j < 4; ++j) w[i][j] = h[i][j].mid();
    w[i][4 + i] = 1;
  }
  for (int i = 0; i < 4; ++i) {
    const double pivot = w[i][i];
    if (!(pivot < 0 && std::isfinite(pivot))) return false;
    for (double& v : w[i]) v /= pivot;
    for (int j = 0; j < 4; ++j) {
      if (i == j) continue;
      const double f = w[j][i];
      for (int k = 0; k < 8; ++k) w[j][k] -= f * w[i][k];
    }
  }
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j) {
      c[i][j] = w[i][4 + j];
      if (!c[i][j].valid()) return false;
    }
  return true;
}

inline bool negative_definite(M h) {
  for (int i = 0; i < 4; ++i) {
    if (!(h[i][i].h < 0)) return false;
    for (int j = i + 1; j < 4; ++j)
      for (int k = i + 1; k < 4; ++k)
        h[j][k] = h[j][k] + h[j][i] * h[i][k] / (0 - h[i][i]);
  }
  return true;
}

struct LocalBox {
  V solution, region;
};

struct Contraction {
  const std::vector<I>& data;
  const std::array<bool, 4> fixed;
  const V anchor;
  int& used;
  int limit;
  int contacts = 0;

  // Pad the fixed rows with the Hessian of -||theta_fixed-anchor||^2 / 2.
  // This leaves the free score equations and their Jacobian unchanged.
  bool evaluate(V v, Result& result) const {
    if (used >= limit) return false;
    ++used;
    for (int i = 0; i < 4; ++i)
      if (fixed[i]) v[i] = anchor[i];
    result = derivatives(data, v, contacts);
    if (!result.valid()) return false;
    for (int i = 0; i < 4; ++i) {
      if (!fixed[i]) continue;
      result.g[i] = 0;
      for (int j = 0; j < 4; ++j)
        result.H[i][j] = result.H[j][i] = i == j ? -1 : 0;
    }
    return true;
  }

  bool correction(const V& p, V& step, M& c) const {
    Result s;
    if (!evaluate(p, s) || !precondition(s.H, c)) return false;
    for (int i = 0; i < 4; ++i) {
      step[i] = 0;
      for (int j = 0; j < 4; ++j) step[i] = step[i] + c[i][j] * s.g[j];
      if (!step[i].valid()) return false;
    }
    return true;
  }

  bool solve(LocalBox& out) const {
    V p = anchor, step;
    M c;
    for (int it = 0; it < 7; ++it) {
      if (!correction(p, step, c)) return false;
      double change = 0;
      for (int i = 0; i < 4; ++i) {
        if (fixed[i]) continue;
        change = std::max(change, std::abs(step[i].mid()));
        p[i] = p[i].l - step[i].mid();
      }
      if (change < 1e-13) break;
    }
    if (!correction(p, step, c)) return false;
    // Close to a second support endpoint, the Hessian enclosure can
    // lose definiteness well before the coefficient accuracy floor.
    // Retry on smaller boxes about the same corrected center, charging
    // the full derivative pass and rechecking strict inclusion each time.
    for (double radius : {1e-8, 1e-9, 1e-10, 1e-11}) {
      if (used >= limit) return false;
      if (enclose(p, step, c, radius, out)) return true;
    }
    return false;
  }

  bool enclose(const V& p, const V& step, const M& c, double radius, LocalBox& out) const {
    V box;
    for (int i = 0; i < 4; ++i) box[i] = p[i] + sym(radius);
    Result region;
    if (!evaluate(box, region) || !negative_definite(region.H)) return false;
    out.region = box;
    M residual{};
    for (int i = 0; i < 4; ++i)
      for (int j = 0; j < 4; ++j) {
        residual[i][j] = i == j;
        for (int k = 0; k < 4; ++k)
          residual[i][j] = residual[i][j] - c[i][k] * region.H[k][j];
      }
    // Strict contraction followed by three intersections of its image.
    for (int it = 0; it < 4; ++it) {
      V next;
      for (int i = 0; i < 4; ++i) {
        I y = p[i] - step[i], norm;
        for (int j = 0; j < 4; ++j) {
          y = y + residual[i][j] * (box[j] - p[j]);
          norm = norm + residual[i][j].mag();
        }
        if (!y.valid() || !(norm.h < 1)) return false;
        if (!it && !(y.l > box[i].l && y.h < box[i].h)) return false;
        next[i] = I(std::max(y.l, box[i].l), std::min(y.h, box[i].h));
        if (!next[i].valid()) return false;
      }
      box = next;
    }
    for (int i = 0; i < 4; ++i)
      if (fixed[i]) box[i] = anchor[i];
    out.solution = box;
    return true;
  }
};

struct LocalProof {
  V coefficients;
  I loglik, representative;
};

// The input is a proposal from fit_restricted. All observations must be
// interior. A free shape on a bound also needs a strict inward score.
inline bool polish(span x, const Holds& h, FitResult& fit, double tol, int limit,
                   LocalProof& proof) {
  if (!supported() || fit.status != FitStatus::uncertified || x.empty() || x.size() > 10000 ||
      !(tol > 0 && tol < 1) || !fkml_detail::valid(fit.mu, fit.sigma, fit.a, fit.b) ||
      (h.mu && *h.mu != fit.mu) || (h.sigma && *h.sigma != fit.sigma) ||
      (h.a && *h.a != fit.a) || (h.b && *h.b != fit.b)) return false;
  const double m = fit.mu, s = fit.sigma;
  std::vector<I> data;
  data.reserve(x.size());
  for (double y : x) data.push_back((I(y) - m) / s);
  const std::array<bool, 4> fixed{h.mu.has_value(), h.sigma.has_value(),
                                 h.a || std::abs(fit.a) == 1, h.b || std::abs(fit.b) == 1};
  const Contraction search{data, fixed, {0, 1, fit.a, fit.b}, fit.evaluations, limit};
  LocalBox enclosure;
  if (!search.solve(enclosure)) return false;
  const V& root = enclosure.solution;
  if ((fixed[2] && !h.a) || (fixed[3] && !h.b)) {
    if (fit.evaluations >= limit) return false;
    ++fit.evaluations;
    const auto v = derivatives(data, root);
    if (!v.valid()) return false;
    if (fixed[2] && !h.a && !((fit.a * v.g[2]).l > 0)) return false;
    if (fixed[3] && !h.b && !((fit.b * v.g[3]).l > 0)) return false;
  }

  const I scale = h.sigma ? I(s) : I(s) / root[1];
  const V bounds{h.mu ? I(m) : m - root[0] * scale, scale, root[2], root[3]};
  if (!(scale.l > 0)) return false;
  V point;
  for (int i = 0; i < 4; ++i) {
    if (!bounds[i].valid()) return false;
    point[i] = bounds[i].mid();
    if (fixed[i]) continue;
    const double floor = i < 2 ? scale.l : 1;
    const I allowed = I(tol) * std::max({floor, bounds[i].l, -bounds[i].h});
    if (!((bounds[i] - point[i]).mag() <= allowed.l)) return false;
  }

  // Re-evaluate the actual binary64 representative. The tangent inequality
  // on the certified face encloses the likelihood at the exact local fit.
  const V actual{h.mu ? I(0) : (m - point[0]) / point[1],
                 h.sigma ? I(1) : I(s) / point[1], point[2], point[3]};
  for (int i = 0; i < 4; ++i)
    if (!(enclosure.region[i].l <= actual[i].l && actual[i].h <= enclosure.region[i].h))
      return false;
  if (fit.evaluations >= limit) return false;
  ++fit.evaluations;
  const auto at = derivatives(data, actual);
  if (!at.valid()) return false;
  I lower = at.ll - static_cast<double>(x.size()) * log_positive(s), upper = lower;
  for (int i = 0; i < 4; ++i)
    if (!fixed[i]) upper = upper + at.g[i] * (root[i] - actual[i]);
  const I optimum(lower.l, upper.h);
  if (!optimum.valid()) return false;
  if (fit.evaluations >= limit) return false;
  ++fit.evaluations;
  long double ll = 0;
  for (double y : x)
    ll += distributions::dfkml(y, point[0].l, point[1].l, point[2].l, point[3].l, true);
  const double reported = static_cast<double>(ll);
  const I allowance = I(1e-10) * std::max({1., optimum.l, -optimum.h});
  if (!((optimum - reported).mag() <= allowance.l)) return false;
  proof = {bounds, optimum, lower};
  fit = {FitStatus::local, point[0].l, point[1].l, point[2].l, point[3].l, reported, fit.evaluations};
  return true;
}

}  // namespace cppunivariate::fkml::proof
