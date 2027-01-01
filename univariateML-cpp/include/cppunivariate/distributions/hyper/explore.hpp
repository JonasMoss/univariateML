// Bounded nomination search for joint urn fits whose certificate did not
// close. Included by mle.hpp after the one-coordinate searches.
//
// Write s for the smaller design and N for the population. Given both, the
// larger design m has a unimodal likelihood, solved by bisection. The
// remaining coordinates are searched near the mean ridge s*m/N = mean(x):
// every retained s starts from the best population on a logarithmic grid,
// and the best starts climb over neighbouring integers. The number of
// profiles is bounded in advance, so the search always finishes; it proves
// nothing about designs it did not visit.
#pragma once

namespace cppunivariate {
namespace hyper_detail {

struct Nominee {
  hyper_cert::Urn urn;
  double loglik = -INFINITY;
};

struct Exploration {
  Nominee best;
  // Best visited limit: size zero is Poisson, otherwise the binomial size.
  double face = -INFINITY;
  double face_size = 0;
  int evaluations = 0;
};

constexpr double kExploreCells = 4e6; // elementary mass or ratio terms
constexpr double kExplorePopulation = 1e12;

class Explorer {
  const Counts& c_;
  const double held_N_, held_s_;
  const double mean_;
  double starts_;
  Exploration out_;

  Nominee profile(double s, double N) {
    const double lo = c_.max, hi = N - s + c_.min;
    if (!(hi >= lo) || s > N) return {};
    const auto peak = unimodal_peak(lo, hi, false,
        [&](double t) { return increment_m(c_, N, s, t); });
    out_.evaluations += peak.evaluations + 1;
    return score({static_cast<std::uint64_t>(N), static_cast<std::uint64_t>(peak.at),
                  static_cast<std::uint64_t>(s)});
  }
  Nominee score(hyper_cert::Urn u) {
    const double ll = static_cast<double>(fit_loglik(c_, u));
    Nominee point{u, std::isfinite(ll) ? ll : -INFINITY};
    if (point.loglik > out_.best.loglik) out_.best = point;
    return point;
  }
  double lowest(double s) const { return s + c_.max - c_.min; }

  // Coarse height on the ridge, used only to place the population search.
  double ridge(double s, double N) {
    const double m = std::min(std::max(std::round(mean_ * (N / s)), c_.max), N - s + c_.min);
    double ll = 0;
    for (std::size_t j = 0; j < c_.value.size(); ++j)
      ll += c_.count[j] * hyper_log_pmf(c_.value[j], N, m, s);
    ++out_.evaluations;
    return std::isfinite(ll) ? ll : -INFINITY;
  }
  double population(double s) {
    const double lo = lowest(s), range = std::log(std::max(2., kExplorePopulation / lo));
    const auto at = [&](double t) { return lo + std::floor(lo * std::expm1(t)); };
    constexpr int cells = 24;
    double t = 0, value = -INFINITY;
    for (int j = 0; j <= cells; ++j) {
      const double z = range * (static_cast<double>(j) / cells) * j / cells;
      const double f = ridge(s, at(z));
      if (f > value) { value = f; t = z; }
    }
    double step = range / cells;
    for (int j = 0; j < 40 && step * lo > .5; ++j, step /= 2)
      for (const double side : {-step, step}) {
        const double z = std::min(std::max(t + side, 0.), range), f = ridge(s, at(z));
        if (f > value) { value = f; t = z; break; }
      }
    return at(t);
  }
  Nominee start(double s) {
    if (std::isfinite(held_N_)) return profile(s, held_N_);
    const double N = population(s);
    Nominee best;
    for (double d = -2; d <= 2; ++d)
      if (N + d >= lowest(s)) {
        const auto p = profile(s, N + d);
        if (p.loglik > best.loglik) best = p;
      }
    return best;
  }
  void climb(Nominee p) {
    // Strides cross the lattice ripples; one is tried last so that the
    // final point beats its immediate neighbours.
    constexpr int passes = 200;
    const double limit = out_.evaluations + kExploreCells / (16. * c_.value.size());
    for (int pass = 0; pass < passes && std::isfinite(p.loglik) && out_.evaluations < limit; ++pass) {
      const double s = static_cast<double>(p.urn.k), N = static_cast<double>(p.urn.N);
      Nominee next = p;
      for (const double stride : {1024., 256., 64., 16., 8., 4., 3., 2., 1.}) {
        for (const double ds : {-stride, 0., stride}) {
          if (std::isfinite(held_s_) && ds != 0) continue;
          for (const double dN : {-stride, 0., stride}) {
            if (std::isfinite(held_N_) && dN != 0) continue;
            if (ds == 0 && dN == 0) continue;
            const double s1 = s + ds, N1 = N + dN;
            if (s1 < c_.max || N1 > kMaxCount || N1 < lowest(s1)) continue;
            const auto q = profile(s1, N1);
            if (q.loglik > next.loglik) next = q;
          }
          // Follow the ridge in population when the design changes.
          if (!std::isfinite(held_N_) && ds != 0 && s + ds >= c_.max) {
            const double N1 = std::round(static_cast<double>(p.urn.m) * (s + ds) / mean_);
            if (N1 >= lowest(s + ds) && N1 <= kMaxCount) {
              const auto q = profile(s + ds, N1);
              if (q.loglik > next.loglik) next = q;
            }
          }
        }
      }
      if (!(next.loglik > p.loglik + 1e-11 * (1 + std::abs(p.loglik)))) return;
      p = next;
    }
  }
  void face(double s) {
    double ll = 0;
    const double p = mean_ / s;
    for (std::size_t j = 0; j < c_.value.size(); ++j)
      ll += c_.count[j] * lbinom_raw(c_.value[j], s, p, 1 - p);
    ++out_.evaluations;
    if (ll > out_.face) { out_.face = ll; out_.face_size = s; }
  }

 public:
  // held_s is the held design; NaN marks a free coordinate.
  Explorer(const Counts& counts, double held_s, double held_N)
      : c_(counts), held_N_(held_N), held_s_(held_s), mean_(counts.sum / counts.h),
        starts_(std::floor(kExploreCells / (300. * counts.value.size()))) {
    starts_ = std::min(20000., std::max(64., starts_));
  }

  Exploration run() {
    if (!(mean_ > 0) || !std::isfinite(mean_) || !(c_.min < c_.max)) return out_;
    const bool free_N = std::isnan(held_N_);
    double lo = c_.max, hi = lo;
    if (std::isfinite(held_s_)) lo = hi = held_s_;
    else if (!free_N) hi = std::floor((held_N_ + c_.min) / 2);
    else {
      // The smaller design is at most mean/(1-sqrt(d)) on a ridge with
      // variance ratio d < 1. Near and above d = 1 only limits remain.
      double square = 0;
      for (std::size_t j = 0; j < c_.value.size(); ++j) {
        const double z = c_.value[j] - mean_;
        square += c_.count[j] * z * z;
      }
      const double d = std::min(square / (c_.h * mean_), .98);
      hi = std::min(std::ceil(4 * mean_ / (1 - std::sqrt(d))) + 64 + lo, kMaxCount / 4);
    }
    if (!(hi >= lo)) return out_;
    if (free_N && std::isnan(held_s_)) {
      double ll = 0;
      for (std::size_t j = 0; j < c_.value.size(); ++j)
        ll += c_.count[j] * (c_.value[j] * std::log(mean_) - mean_ - libm::lgamma(c_.value[j] + 1));
      out_.face = ll;
    }
    // Every design when they fit in the budget, else a geometric subset.
    const double count = hi - lo + 1, visits = free_N ? std::max(64., starts_ / 8) : starts_;
    std::vector<Nominee> visited;
    const double base = std::max(1., lo - mean_), growth = std::log((hi - lo) / base + 1);
    double previous = -1;
    for (double j = 0; j < std::min(count, visits); ++j) {
      double s = lo + j;
      if (count > visits)
        s = std::min(hi, lo + std::floor(base * std::expm1(growth * j / (visits - 1))));
      if (s == previous) continue;
      previous = s;
      if (free_N) face(s);
      const auto p = start(s);
      if (!std::isfinite(p.loglik)) continue;
      visited.push_back(p);
    }
    // Climb from the highest separate peaks of the visited sequence.
    std::vector<Nominee> tops;
    for (std::size_t j = 0; j < visited.size(); ++j)
      if ((j == 0 || visited[j].loglik >= visited[j - 1].loglik) &&
          (j + 1 == visited.size() || visited[j].loglik > visited[j + 1].loglik))
        tops.push_back(visited[j]);
    std::sort(tops.begin(), tops.end(),
              [](const Nominee& a, const Nominee& b) { return a.loglik > b.loglik; });
    constexpr std::size_t retained = 8;
    if (tops.size() > retained) tops.resize(retained);
    for (const auto& p : tops) climb(p);
    if (free_N && std::isnan(held_s_) && out_.face_size > 0) {
      // Binomial sizes between the visited designs: climb the face as well.
      for (double step = std::max(1., std::floor(out_.face_size / 2)); step >= 1;
           step = std::floor(step / 2)) {
        const double s = out_.face_size;
        for (const double side : {-step, step}) if (s + side >= c_.max) face(s + side);
      }
    }
    return out_;
  }
};

} // namespace hyper_detail
} // namespace cppunivariate
