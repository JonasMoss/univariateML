// Bounded search over the number of trials for free-size fits whose size
// certificate did not close. Included by mle.hpp.
//
// With one shape held the profile L(N) = max_b l(N, b) is a smooth function
// of N, but it can rise again far beyond the sizes an enumeration can
// afford. Sizes are visited on a grid that is dense at max(x) and geometric
// beyond it, and the highest separate peaks are refined to neighbouring
// integers. Point likelihoods use the O(1) mass function, so one profile
// costs the same at every size. The number of profiles is fixed in advance.
// Nothing is proved about sizes that were not visited.
#pragma once

namespace cppunivariate {
namespace bbinom_detail {

constexpr double kExploreSize = 1e7; // the largest size a fixed-size fit accepts

struct SizePoint {
  double size = NAN, alpha = NAN, beta = NAN, loglik = -INFINITY;
};

struct Exploration {
  SizePoint best;
  double far = -INFINITY;  // profile at the largest visited size
  double face = -INFINITY; // negative binomial limit, held alpha only
  double prob = NAN;
};

class SizeExplorer {
  std::vector<std::pair<int, double>> counts_;
  const double alpha_, beta_, last_;
  double h_ = 0, mean_ = 0;
  int max_ = 0;
  Exploration out_;

  double height(double N, double a, double b) const {
    double ll = 0, carry = 0;
    for (const auto& c : counts_) {
      const double term = c.second * distributions::dbbinom(c.first, N, a, b, true) - carry;
      const double next = ll + term;
      carry = (next - ll) - term;
      ll = next;
    }
    return std::isfinite(ll) ? ll : -INFINITY;
  }
  SizePoint profile(double N) {
    SizePoint out{N, alpha_, beta_, -INFINITY};
    const bool free_a = std::isnan(alpha_), free_b = std::isnan(beta_);
    if (!free_a && !free_b) out.loglik = height(N, alpha_, beta_);
    else if (mean_ < N) {
      const double held = free_a ? beta_ : alpha_;
      const double odds = free_a ? mean_ / (N - mean_) : (N - mean_) / mean_;
      const auto at = [&](double u) {
        const double shape = held * odds * std::exp(u);
        return free_a ? height(N, shape, held) : height(N, held, shape);
      };
      // Scan around the moment ratio; widen while the best cell is an end.
      constexpr double step = 1;
      double u = 0, value = at(0), left = -INFINITY, right = -INFINITY;
      const auto walk = [&](double side) {
        double behind = value, best_u = u, best = value;
        for (int j = 1; j <= 60; ++j) {
          const double v = at(side * j * step);
          if (v > best) { best = v; best_u = side * j * step; }
          if (j >= 4 && v < behind) break;
          behind = v;
        }
        if (best > value) { value = best; u = best_u; }
      };
      walk(1);
      walk(-1);
      left = at(u - step);
      right = at(u + step);
      // Shrinking parabolic steps; halving keeps the bracket when the
      // parabola is unusable.
      double width = step;
      for (int j = 0; j < 40 && width > 1e-9; ++j) {
        const double curve = left - 2 * value + right;
        double move = curve < 0 ? .5 * width * (left - right) / curve : 0;
        if (!(std::abs(move) <= width)) move = 0;
        const double v = move != 0 ? at(u + move) : value;
        if (v > value) { value = v; u += move; }
        width = std::min(width / 4, std::max(width / 64, 2 * std::abs(move)));
        left = at(u - width);
        right = at(u + width);
        if (left > value) { value = left; u -= width; width *= 2; left = at(u - width); right = at(u + width); }
        else if (right > value) { value = right; u += width; width *= 2; left = at(u - width); right = at(u + width); }
        // Below this drop the remaining error in the height is rounding.
        if (std::max(value - left, value - right) < 1e-13 * (1 + std::abs(value))) break;
      }
      (free_a ? out.alpha : out.beta) = held * odds * std::exp(u);
      out.loglik = value;
    }
    if (out.loglik > out_.best.loglik) out_.best = out;
    return out;
  }

 public:
  SizeExplorer(ispan x, double alpha, double beta, double last)
      : alpha_(alpha), beta_(beta), last_(std::min(last, kExploreSize)) {
    std::vector<int> sorted(x.begin(), x.end());
    std::sort(sorted.begin(), sorted.end());
    for (int v : sorted) {
      if (counts_.empty() || counts_.back().first != v) counts_.push_back({v, 0});
      counts_.back().second += 1;
      h_ += 1;
      mean_ += v;
    }
    mean_ /= h_;
    max_ = sorted.back();
  }

  Exploration run() {
    if (!(mean_ > 0) || max_ > last_) return out_;
    if (!std::isnan(alpha_) && std::isnan(beta_)) {
      // N, beta -> infinity with beta / N fixed: the mean matches at the maximum.
      out_.prob = alpha_ / (alpha_ + mean_);
      out_.face = 0;
      for (const auto& c : counts_)
        out_.face += c.second * distributions::dnbinom(c.first, alpha_, out_.prob, true);
    }
    constexpr int dense = 16, cells = 64;
    std::vector<SizePoint> visited;
    double previous = max_ - 1;
    const auto visit = [&](double N) {
      N = std::min(N, last_);
      if (N <= previous) return;
      previous = N;
      visited.push_back(profile(N));
    };
    for (int j = 0; j < dense; ++j) visit(max_ + j);
    const double growth = std::log((last_ - max_) / dense + 1);
    for (int j = 1; j <= cells; ++j)
      visit(max_ + std::floor(dense * std::exp(growth * j / cells)));
    visit(last_);
    out_.far = visited.back().loglik;

    std::vector<std::size_t> tops;
    for (std::size_t j = 0; j < visited.size(); ++j)
      if ((j == 0 || visited[j].loglik >= visited[j - 1].loglik) &&
          (j + 1 == visited.size() || visited[j].loglik > visited[j + 1].loglik))
        tops.push_back(j);
    std::sort(tops.begin(), tops.end(),
              [&](std::size_t a, std::size_t b) { return visited[a].loglik > visited[b].loglik; });
    constexpr std::size_t retained = 4;
    if (tops.size() > retained) tops.resize(retained);
    for (const auto j : tops) {
      SizePoint p = visited[j];
      const double gap = std::max(p.size - visited[j ? j - 1 : 0].size,
                                  visited[std::min(j + 1, visited.size() - 1)].size - p.size);
      // The last strides are one, so the result beats its integer neighbours.
      for (double stride = std::max(1., std::floor(gap / 2));;
           stride = std::max(1., std::floor(stride / 2))) {
        bool moved = false;
        for (const double side : {-stride, stride}) {
          if (p.size + side < max_ || p.size + side > last_) continue;
          const auto q = profile(p.size + side);
          if (q.loglik > p.loglik) { p = q; moved = true; break; }
        }
        if (stride == 1) {
          // At most a few unit moves remain after halving; the profile is flat
          // to rounding where more would be needed.
          for (int unit = 0; moved && unit < 32; ++unit) {
            moved = false;
            for (const double side : {-1., 1.}) {
              if (p.size + side < max_ || p.size + side > last_) continue;
              const auto q = profile(p.size + side);
              if (q.loglik > p.loglik) { p = q; moved = true; break; }
            }
          }
          break;
        }
      }
    }
    return out_;
  }
};

} // namespace bbinom_detail
} // namespace cppunivariate
