// Bounded search for joint negative-hypergeometric fits whose certificate
// did not close. Included by mle.hpp after the one-coordinate searches.
//
// Given r and the composition m, the population likelihood has a single
// crossing, and given r and N the composition likelihood is unimodal. Either
// is solved exactly, so only (r, m) or r is searched on a grid: every visited
// r starts from its best compositions on a grid that is dense at m = r and
// geometric beyond it, and the best starts climb over neighbouring integers.
// The number of profiles is bounded in advance. Nothing is proved about the
// urns that were not visited.
#pragma once

namespace cppunivariate {
namespace nhyper_detail {

struct UrnPoint {
  double m = NAN, N = NAN, r = NAN, loglik = -INFINITY;
};

struct Exploration {
  UrnPoint best;
  double far = -INFINITY;  // best height among the largest visited urns
  double face = -INFINITY; // growing-urn limit, free population and composition
  double face_r = NAN, face_p = NAN;
  int evaluations = 0;
};

constexpr double kExploreTerms = 4e6; // elementary mass or ratio terms
constexpr double kExplorePopulation = 1e12;

class UrnExplorer {
  const hyper_detail::Counts& c_;
  const double held_r_, held_N_, held_m_, mean_;
  double visits_, limit_;
  Exploration out_;

  // population_increment in plain doubles. An error in the last digits moves
  // the root only where the likelihood is flat to rounding.
  double increment(double N, double m, double r) {
    ++out_.evaluations;
    const double A = N + 1;
    double sum = 0;
    for (std::size_t j = 0; j < c_.value.size(); ++j) {
      const double x = c_.value[j], failures = (A - m) - (x - r);
      const double z = (m * x - r * A) / (A * failures);
      sum += c_.count[j] * (z > -0.5 ? std::log1p(z)
          : std::log((A - m) / A) + std::log((A - x) / failures));
    }
    return sum;
  }
  // Root of the single-crossing increment. Secant steps in log(N) usually
  // land next to it; every second step halves the bracket.
  double population(double r, double m) {
    double lo = m + c_.max - r;
    if (m == r) return lo;
    double hi = std::max(lo, std::min(hyper_detail::kMaxCount,
                                      std::ceil(m * (c_.max / r) * (1 + 1e-13))));
    double flo = NAN, fhi = NAN;
    double next = std::floor(mean_ * (m / r));
    for (int step = 0; lo < hi; ++step) {
      if (!(next >= lo && next < hi)) next = lo + std::floor((hi - lo) / 2);
      const double f = increment(next, m, r);
      if (f > 0) { lo = next + 1; flo = f; } else { hi = next; fhi = f; }
      next = NAN;
      if (step % 2 == 0 && std::isfinite(flo) && std::isfinite(fhi) && flo > fhi) {
        const double width = std::log1p((hi - lo) / lo);
        next = lo + std::floor(lo * std::expm1(width * (flo / (flo - fhi))));
      } else if (step % 2 == 0 && hi - lo > 4) {
        // One side is still an end of the support: step off the last point.
        const double near = std::max(1., std::floor(1e-3 * (1 << std::min(step, 30)) * lo));
        next = std::isfinite(flo) ? lo + near : hi - near;
      }
    }
    return lo;
  }
  UrnPoint score(double r, double m, double N) {
    ++out_.evaluations;
    const double ll = log_likelihood(c_, N, m, r);
    UrnPoint p{m, N, r, std::isfinite(ll) ? ll : -INFINITY};
    if (p.loglik > out_.best.loglik) out_.best = p;
    return p;
  }
  UrnPoint line(double r, double m) {
    if (!(r >= 1 && r <= c_.min && m >= r && m <= hyper_detail::kMaxCount - (c_.max - r))) return {};
    if (std::isfinite(held_N_)) {
      const auto peak = composition_peak(c_, held_N_, r);
      out_.evaluations += peak.evaluations;
      return score(r, peak.at, held_N_);
    }
    return score(r, m, population(r, m));
  }
  // Best composition for one stopping count.
  UrnPoint start(double r) {
    if (std::isfinite(held_N_)) return line(r, r);
    if (std::isfinite(held_m_)) return line(r, held_m_);
    constexpr int dense = 16, cells = 48;
    std::vector<UrnPoint> visited;
    const double last = std::min(hyper_detail::kMaxCount / 4,
        std::max(kExplorePopulation, 1024 * c_.max)) * (r / mean_);
    double previous = r - 1;
    const auto visit = [&](double m) {
      if (m <= previous) return;
      previous = m;
      visited.push_back(line(r, m));
    };
    for (int j = 0; j < dense; ++j) visit(r + j);
    const double growth = std::log(std::max(2., (last - r) / dense));
    for (int j = 1; j <= cells; ++j) visit(r + std::floor(dense * std::exp(growth * j / cells)));
    out_.far = std::max(out_.far, visited.back().loglik);
    // Halve the grid spacing around the two highest separate peaks.
    std::vector<std::size_t> tops;
    for (std::size_t j = 0; j < visited.size(); ++j)
      if ((j == 0 || visited[j].loglik >= visited[j - 1].loglik) &&
          (j + 1 == visited.size() || visited[j].loglik > visited[j + 1].loglik)) tops.push_back(j);
    std::sort(tops.begin(), tops.end(), [&](std::size_t a, std::size_t b) {
      return visited[a].loglik > visited[b].loglik; });
    if (tops.size() > 2) tops.resize(2);
    UrnPoint best;
    for (const auto j : tops) {
      UrnPoint p = visited[j];
      const double gap = std::max(p.m - visited[j ? j - 1 : 0].m,
                                  visited[std::min(j + 1, visited.size() - 1)].m - p.m);
      for (double stride = std::floor(gap / 2); stride >= 1; stride = std::floor(stride / 2))
        for (const double side : {-stride, stride}) {
          const auto q = line(r, p.m + side);
          if (q.loglik > p.loglik) { p = q; break; }
        }
      if (p.loglik > best.loglik) best = p;
    }
    return best;
  }
  void climb(UrnPoint p) {
    // Several strides cross the lattice ripples in m; one is tried last.
    const double stop = out_.evaluations + limit_ / 8;
    for (int pass = 0; pass < 100 && std::isfinite(p.loglik) && out_.evaluations < stop; ++pass) {
      UrnPoint next = p;
      const auto keep = [&](const UrnPoint& q) { if (q.loglik > next.loglik) next = q; };
      for (const double stride : {256., 64., 16., 8., 4., 3., 2., 1.}) {
        if (std::isnan(held_r_)) for (const double dr : {-stride, stride}) {
          if (p.r + dr < 1 || p.r + dr > c_.min) continue;
          if (std::isfinite(held_N_) || std::isfinite(held_m_)) { keep(line(p.r + dr, p.m)); continue; }
          const double m = std::round(p.m * ((p.r + dr) / p.r));
          for (const double dm : {-1., 0., 1.}) keep(line(p.r + dr, m + dm));
          keep(line(p.r + dr, p.m + dr));
        }
        if (std::isnan(held_N_) && std::isnan(held_m_))
          for (const double dm : {-stride, stride}) keep(line(p.r, p.m + dm));
      }
      if (!(next.loglik > p.loglik + 1e-12 * (1 + std::abs(p.loglik)))) return;
      p = next;
    }
  }
  void face(double r) {
    // P(T = x) tends to (r/x) times a binomial mass at r successes in x.
    const double p = r / mean_;
    double ll = 0;
    for (std::size_t j = 0; j < c_.value.size(); ++j)
      ll += c_.count[j] * (std::log(r / c_.value[j]) +
          hyper_detail::lbinom_raw(r, c_.value[j], p, (mean_ - r) / mean_));
    ++out_.evaluations;
    if (ll > out_.face) { out_.face = ll; out_.face_r = r; out_.face_p = p; }
  }

 public:
  UrnExplorer(const hyper_detail::Counts& counts, double held_r, double held_N, double held_m)
      : c_(counts), held_r_(held_r), held_N_(held_N), held_m_(held_m), mean_(counts.sum / counts.h),
        limit_(kExploreTerms / static_cast<double>(counts.value.size())) {
    // About 2000 terms per value for a composition grid and 60 for one line.
    const bool joint = std::isnan(held_N) && std::isnan(held_m);
    visits_ = std::max(joint ? 8. : 64., std::floor(limit_ / (joint ? 4000 : 120)));
  }

  Exploration run() {
    if (!(c_.min >= 1 && c_.min < c_.max) || !std::isfinite(mean_)) return out_;
    double lo = 1, hi = c_.min;
    if (std::isfinite(held_r_)) lo = hi = held_r_;
    if (std::isfinite(held_m_)) hi = std::min(hi, held_m_);
    if (!(lo >= 1 && hi >= lo && hi <= c_.min)) return out_;
    const bool joint = std::isnan(held_N_) && std::isnan(held_m_);
    // Every stopping count when they fit, else a subset dense at both ends.
    std::vector<double> stops;
    const double count = hi - lo + 1;
    if (count <= visits_) for (double r = lo; r <= hi; ++r) stops.push_back(r);
    else {
      const double half = std::floor(visits_ / 2), growth = std::log(count / 2);
      for (double j = 0; j < half; ++j) {
        const double d = std::floor(std::exp(growth * j / (half - 1))) - 1;
        stops.push_back(lo + d);
        stops.push_back(hi - d);
      }
      std::sort(stops.begin(), stops.end());
      stops.erase(std::unique(stops.begin(), stops.end()), stops.end());
    }
    std::vector<UrnPoint> visited;
    for (const double r : stops) {
      if (joint) face(r);
      visited.push_back(start(r));
    }
    std::vector<UrnPoint> tops;
    for (std::size_t j = 0; j < visited.size(); ++j)
      if ((j == 0 || visited[j].loglik >= visited[j - 1].loglik) &&
          (j + 1 == visited.size() || visited[j].loglik > visited[j + 1].loglik)) tops.push_back(visited[j]);
    std::sort(tops.begin(), tops.end(),
              [](const UrnPoint& a, const UrnPoint& b) { return a.loglik > b.loglik; });
    if (tops.size() > 4) tops.resize(4);
    for (const auto& p : tops) climb(p);
    if (joint && std::isnan(held_r_))
      for (double step = std::floor(count / 2); step >= 1; step = std::floor(step / 2)) {
        const double r = out_.face_r;
        for (const double side : {-step, step})
          if (r + side >= lo && r + side <= hi) face(r + side);
      }
    return out_;
  }
};

} // namespace nhyper_detail
} // namespace cppunivariate
