// Hypergeometric MLE: one-parameter searches and a finite grid with N held.
//
// Coefficients: N (population size), m (successes in the population) and
// k (draws); R's stats::dhyper(x, m, n = N - m, k). Observations are iid
// repetitions from the same urn. With k held, at most one of N, m is
// estimated on a feasible integer set:
//
//   known N, k: m in [max(x), N - k + min(x)];
//   known m, k: N in [m + k - min(x), infinity).
//
// Both one-parameter likelihoods are unimodal, so the maximiser is the last
// t at which the adjacent log-ratio D(t) = log L(t) - log L(t - 1) is
// positive; the fitter brackets that sign change and bisects it.
//
// * m: L(m + 1) / L(m) = prod_i (m + 1) / (m + 1 - x_i) *
//   (N - m - k + x_i) / (N - m), positive factors that never increase in m;
//   for k >= 1 every observation has a strictly decreasing factor.
// * N: D(N) >= 0 iff A(N) >= G(N), where A(u) = (u - m)(u - k) / u and G is
//   the geometric mean of u - m - (k - x_i). G is concave, so A - G is
//   convex; it tends to -mean(x) < 0, so it never increases and has at most
//   one zero: D changes sign once, from + to -. Once D(t) <= 0, L does not
//   increase beyond t (the tail certificate). For u > m + k, log1p(z) <= z
//   bounds D(u)/h by (k - mean(x))/(u - m - k) - k/u. Thus D(u) < 0
//   for every u > k (m + k) / mean(x), so doubling from the
//   lower end reaches a certificate after finitely many steps.
//
// The certified path encloses each ratio and uses exact products at an
// overlap. The exploratory fallback uses compensated log1p sums.
// Integers are exact in double precision only up to 2^53, so every count is
// at most 2^53 - 1.

#pragma once
#include "../../core/libm.hpp"
#include "../../core/outcome.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/discrete_stop.hpp"
#include "../../core/precision.hpp"

#include "../../core/span.hpp"
#include "certificate.hpp"

#include <algorithm>
#include <array>
#include <cfloat>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <numeric>
#include <limits>
#include <optional>
#include <vector>

namespace cppunivariate {

enum class HyperStatus {
  Ok = 0,
  Tie,           // two adjacent maximisers; `tie` holds the larger one
  Unidentified,  // every feasible value maximises (k = 0, or m = 0 for N)
  AllZero,       // N free, m, k > 0, all x = 0: sup at N -> infinity
  BothFree,      // N and m both free: not supported
  FaceUnresolved, // no strict improvement found in the exploratory search
  FaceTie,       // a finite point matched the face numerically; globality unknown
  InvalidInput,  // not whole numbers in [0, 2^53 - 1], k > N or m > N
  Infeasible,    // no admissible value gives all observations probability
  NumericalFailure, // finite grid exceeds budget or nonfinite likelihood
  TooLarge,      // the maximising N would exceed 2^53 - 1
  Limit,         // certified escape to the named Poisson or binomial face
  Refuted        // the exploratory urn lost a strict comparison
};

struct HyperResult {
  double N;
  double m;
  double k;
  double logLik;
  double tie;  // other end of a tie / unidentified set, else NaN
  int iterations;
  HyperStatus status;
  StopDetail stop_detail{};
  bool certified = true;
  // False when another count vector attains exactly the same likelihood:
  // 1 = the (m, k) swap, 2 = a constant sample (point-mass likelihood one on a
  // continuum of vectors), 3 = size one (only m / N enters). Set by hyper_mle.
  bool unique = true;
  int non_unique_reason = 0;
  bool uniqueness_known = true; bool singleton_proved = false;
  MaximizerSet maximizers{};
};

namespace hyper_detail {

constexpr double kMaxCount = 9007199254740991.0;  // 2^53 - 1

inline bool is_count(double v) {
  return v >= 0.0 && v <= kMaxCount && v == std::floor(v);
}

// Loader's saddle-point decomposition of the binomial pmf, as in R's
// dbinom_raw: stirlerr(n) = log(n!) - log(sqrt(2 pi n) (n / e)^n) for
// whole n >= 1 and bd0(x, np) = x log(x / np) + np - x.
inline double stirlerr(double n) {
  static const double table[16] = {
      0.0,
      0.08106146679532725821967,
      0.04134069595540929409382,
      0.02767792568499833914879,
      0.02079067210376509311152,
      0.01664469118982119216319,
      0.01387612882307074799875,
      0.01189670994589177009506,
      0.01041126526197209649748,
      0.009255462182712732917729,
      0.008330563433362871256469,
      0.007573675487951840794972,
      0.006942840107209529865664,
      0.00640899418800420706844,
      0.005951370112758847735624,
      0.005554733551962801371039};
  if (n <= 15.0) return table[static_cast<int>(n)];
  const double s0 = 1.0 / 12, s1 = 1.0 / 360, s2 = 1.0 / 1260,
               s3 = 1.0 / 1680, s4 = 1.0 / 1188;
  const double nn = n * n;
  if (n > 500) return (s0 - s1 / nn) / n;
  if (n > 80) return (s0 - (s1 - s2 / nn) / nn) / n;
  if (n > 35) return (s0 - (s1 - (s2 - s3 / nn) / nn) / nn) / n;
  return (s0 - (s1 - (s2 - (s3 - s4 / nn) / nn) / nn) / nn) / n;
}

inline double bd0(double x, double np) {
  if (std::fabs(x - np) < 0.1 * (x + np)) {
    double v = (x - np) / (x + np);
    double s = (x - np) * v;
    if (std::fabs(s) < DBL_MIN) return s;
    double ej = 2.0 * x * v;
    v *= v;
    for (int j = 1; j < 1000; ++j) {
      ej *= v;
      const double s1 = s + ej / (2 * j + 1);
      if (s1 == s) return s1;
      s = s1;
    }
  }
  return x * std::log(x / np) + np - x;
}

// log of C(n, x) p^x q^(n - x) for whole 0 <= x <= n, p + q = 1.
inline double lbinom_raw(double x, double n, double p, double q) {
  constexpr double kNegInf = -std::numeric_limits<double>::infinity();
  if (p == 0.0) return x == 0.0 ? 0.0 : kNegInf;
  if (q == 0.0) return x == n ? 0.0 : kNegInf;
  if (x == 0.0) {
    if (n == 0.0) return 0.0;
    return p < 0.1 ? -bd0(n, n * q) - n * p : n * std::log(q);
  }
  if (x == n) return q < 0.1 ? -bd0(n, n * p) - n * q : n * std::log(p);
  const double lc = stirlerr(n) - stirlerr(x) - stirlerr(n - x) -
                    bd0(x, n * p) - bd0(n - x, n * q);
  const double lf = 1.837877066409345483560659472811 + std::log(x) +
                    std::log1p(-x / n);
  return lc - 0.5 * lf;
}

// Distinct observed values and their multiplicities.
struct Counts {
  std::vector<double> value;
  std::vector<double> count;
  double h = 0.0, sum = 0.0, min = 0.0, max = 0.0;
};

inline Counts tabulate(span x) {
  std::vector<double> v(x.begin(), x.end());
  std::sort(v.begin(), v.end());
  Counts c;
  for (double z : v) {
    if (c.value.empty() || c.value.back() != z) {
      c.value.push_back(z);
      c.count.push_back(0.0);
    }
    c.count.back() += 1.0;
    c.sum += z;
  }
  c.h = static_cast<double>(v.size());
  c.min = v.front();
  c.max = v.back();
  return c;
}

inline std::uint64_t minimum_population(const Counts& c, double m, double k) {
  const auto marks = static_cast<std::uint64_t>(std::isnan(m) ? c.max : m);
  const auto draws = static_cast<std::uint64_t>(std::isnan(k) ? c.max : k);
  return marks + draws - static_cast<std::uint64_t>(c.min);
}

// Neumaier-compensated sum that also accumulates the term magnitudes.
struct Sum {
  CPPUNIV_EXTENDED_REAL s = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L), c = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L), scale = CPPUNIV_EXTENDED_LITERAL(0.0,0.0L);
  void add(CPPUNIV_EXTENDED_REAL t) {
    const CPPUNIV_EXTENDED_REAL u = s + t;
    c += std::fabs(s) >= std::fabs(t) ? (s - u) + t : (t - u) + s;
    s = u;
    scale += std::fabs(t);
  }
  CPPUNIV_EXTENDED_REAL value() const { return s + c; }
};

// Compensated difference a*b-c*d. The fused residual preserves small
// integer differences even when the individual products exceed 2^64.
inline CPPUNIV_EXTENDED_REAL product_difference(CPPUNIV_EXTENDED_REAL a, CPPUNIV_EXTENDED_REAL b,
                                      CPPUNIV_EXTENDED_REAL c, CPPUNIV_EXTENDED_REAL d) {
  const CPPUNIV_EXTENDED_REAL ab = a * b;
  return libm::fma(-c, d, ab) + libm::fma(a, b, -ab);
}

// Combine the two factors before taking logs. This avoids cancellation of
// O(k/N) terms when the adjacent log-ratio is only O(1/N^2).
inline Sum increment_m(const Counts &c, double N, double k, double m) {
  Sum d;
  for (std::size_t j = 0; j < c.value.size(); ++j) {
    const CPPUNIV_EXTENDED_REAL v = c.value[j], w = c.count[j];
    const CPPUNIV_EXTENDED_REAL failures = static_cast<CPPUNIV_EXTENDED_REAL>(N) - m + 1;
    const CPPUNIV_EXTENDED_REAL z = product_difference(v, N + CPPUNIV_EXTENDED_LITERAL(1.0,1.0L), m, k) /
                          ((m - v) * failures);
    if (std::fabs(z) < CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)) {
      d.add(w * std::log1p(z));
    } else {
      if (v > 0) d.add(w * std::log1p(v / (m - v)));
      if (v < k) d.add(w * std::log1p(-(k - v) / failures));
    }
  }
  return d;
}

inline Sum increment_N(const Counts &c, double m, double k, double N) {
  Sum d;
  for (std::size_t j = 0; j < c.value.size(); ++j) {
    const CPPUNIV_EXTENDED_REAL v = c.value[j], w = c.count[j], y = k - v;
    const CPPUNIV_EXTENDED_REAL remaining = static_cast<CPPUNIV_EXTENDED_REAL>(N) - m - y;
    const CPPUNIV_EXTENDED_REAL z = product_difference(m, k, N, v) /
                          (static_cast<CPPUNIV_EXTENDED_REAL>(N) * remaining);
    if (std::fabs(z) < CPPUNIV_EXTENDED_LITERAL(0.5,0.5L)) {
      d.add(w * std::log1p(z));
    } else {
      if (y > 0) d.add(w * std::log1p(y / remaining));
      d.add(w * std::log1p(-static_cast<CPPUNIV_EXTENDED_REAL>(k) / N));
    }
  }
  return d;
}

// Cancel the factors of each adjacent likelihood ratio against the running
// rational product. An exhausted integer range leaves the tie unproved.
inline bool exact_adjacent_tie(span x, double upper, const HyperResult& fit,
                               bool free_population, bool free_draws) {
  const std::uint64_t t = upper;
  const std::uint64_t N = fit.N, m = fit.m, k = fit.k;
  constexpr auto limit = std::numeric_limits<std::uint64_t>::max();
  std::uint64_t numerator = 1, denominator = 1;
  for (double observation : x) {
    const std::uint64_t v = observation;
    const auto held = free_draws ? m : k;
    const auto available = free_population ? t - m : N - t + 1;
    std::array<std::uint64_t, 3> top{numerator,
        free_population ? t - k : t,
        free_population ? available : available - (held - v)};
    std::array<std::uint64_t, 3> bottom{denominator,
        free_population ? t : t - v,
        free_population ? available - (k - v) : available};
    for (auto& a : top) {
      if (a == 0) return false;
      for (auto& b : bottom) {
        if (b == 0) return false;
        const auto divisor = std::gcd(a, b);
        a /= divisor;
        b /= divisor;
      }
    }
    numerator = denominator = 1;
    for (std::size_t j = 0; j < top.size(); ++j) {
      if (top[j] > limit / numerator || bottom[j] > limit / denominator) return false;
      numerator *= top[j];
      denominator *= bottom[j];
    }
  }
  return numerator == denominator;
}

// Rounding bound for D, relative to its summed term magnitudes: each term
// is log1p of a once-rounded ratio of exact integers.
constexpr CPPUNIV_EXTENDED_REAL kTieUlps = 64 * std::numeric_limits<CPPUNIV_EXTENDED_REAL>::epsilon();

struct Peak {
  double at;
  double tie;
  int evaluations;
  bool too_large;
};

// Last t in [lo, hi] (or [lo, 2^53 - 1] when open) with D(t) > 0, or lo,
// for a D that changes sign at most once, from + to -.
template <typename Increment>
inline Peak unimodal_peak(double lo, double hi, bool open, Increment D) {
  Peak p{lo, std::numeric_limits<double>::quiet_NaN(), 0, false};
  if (!open && lo == hi) return p;
  auto rising = [&](double t) {
    ++p.evaluations;
    return D(t).value() > 0;
  };
  double a = lo, b = hi + 1.0;  // L(hi + 1) = 0 on a closed interval
  if (open) {
    for (double step = 1.0;; step *= 2.0) {
      const double t = std::min(lo + step, kMaxCount + 1.0);
      if (!rising(t)) {
        b = t;
        break;
      }
      a = t;
      if (t == kMaxCount + 1.0) {
        p.too_large = true;
        return p;
      }
    }
  }
  while (b - a > 1.0) {
    const double mid = a + std::floor((b - a) / 2.0);
    if (rising(mid)) a = mid; else b = mid;
  }
  auto flat = [&](double t) {
    ++p.evaluations;
    const Sum d = D(t);
    return std::fabs(d.value()) <= kTieUlps * d.scale;
  };
  p.at = a;
  if (a > lo && flat(a)) {
    p.at = a - 1.0;
    p.tie = a;
  } else if ((open ? a <= kMaxCount : a < hi) && flat(a + 1.0)) {
    p.tie = a + 1.0;
  }
  return p;
}

// Finite-grid policy: at most 10^7 likelihood evaluations. Compare to the
// final maximum, avoiding chained ties.
constexpr CPPUNIV_EXTENDED_REAL kGridBudget = 10000000;
constexpr std::uint64_t kSeedPopulations = 128;

// The negative-hypergeometric grid also uses this helper.
inline CPPUNIV_EXTENDED_REAL grid_choose(CPPUNIV_EXTENDED_REAL n, CPPUNIV_EXTENDED_REAL k) {
  return libm::lgamma(n + 1) - libm::lgamma(k + 1) - libm::lgamma(n - k + 1);
}

inline bool grid_tied(CPPUNIV_EXTENDED_REAL a, CPPUNIV_EXTENDED_REAL b) {
  return std::fabs(a - b) <= 64 * std::numeric_limits<double>::epsilon() *
      std::max(std::fabs(a), std::fabs(b));
}

}  // namespace hyper_detail

// log P(X = x) for X ~ Hypergeometric(N, m, k), with whole N, m, k,
// m <= N, k <= N; R's dhyper(x, m, N - m, k, log = TRUE).
inline double hyper_log_pmf(double x, double N, double m, double k) {
  constexpr double kNegInf = -std::numeric_limits<double>::infinity();
  if (x != std::floor(x) || x < std::max(0.0, k - (N - m)) ||
      x > std::min(k, m)) {
    return kNegInf;
  }
  if (k == 0.0) return 0.0;
  const double p = k / N, q = (N - k) / N;
  return hyper_detail::lbinom_raw(x, m, p, q) +
         hyper_detail::lbinom_raw(k - x, N - m, p, q) -
         hyper_detail::lbinom_raw(k, N, p, q);
}

namespace hyper_detail {

inline CPPUNIV_EXTENDED_REAL fit_loglik(const Counts& c, hyper_cert::Urn u) {
  if (!hyper_cert::compatible(u, c.min, c.max)) return -INFINITY;
  const bool complement = hyper_cert::short_draw(u);
  Sum loglik;
  for (std::size_t j = 0; j < c.value.size(); ++j) {
    const auto x = static_cast<std::uint64_t>(c.value[j]);
    const auto observed = complement ? u.m - x : x;
    // Direct factors keep a near-full design away from differences of lgammas.
    if (complement && u.k <= 32) {
      Sum mass;
      hyper_cert::mass_factors(u, observed, true, [&](std::uint64_t a, std::uint64_t b) {
        const auto denominator = static_cast<CPPUNIV_EXTENDED_REAL>(b);
        if (a >= b)
          mass.add(std::log1p(static_cast<CPPUNIV_EXTENDED_REAL>(a - b) / denominator));
        else if (a >= b / 2)
          mass.add(std::log1p(-static_cast<CPPUNIV_EXTENDED_REAL>(b - a) / denominator));
        else
          mass.add(std::log(static_cast<CPPUNIV_EXTENDED_REAL>(a) / denominator));
      });
      const auto value = mass.value();
      if (!std::isfinite(value)) return value;
      loglik.add(c.count[j] * std::min(value, CPPUNIV_EXTENDED_LITERAL(0.0,0.0L)));
    } else {
      const double value = hyper_log_pmf(observed, u.N, u.m, u.k);
      if (!std::isfinite(value)) return value;
      loglik.add(c.count[j] * std::min(value, 0.));
    }
  }
  return loglik.value();
}

inline bool valid_witness(span x, double N, double m, double k, double loglik) {
  if (!std::isfinite(loglik) || !is_count(N) || !is_count(m) || !is_count(k) || x.empty())
    return false;
  const auto endpoints = std::minmax_element(x.begin(), x.end());
  return hyper_cert::compatible({static_cast<std::uint64_t>(N),
      static_cast<std::uint64_t>(m), static_cast<std::uint64_t>(k)},
      *endpoints.first, *endpoints.second);
}

inline bool is_atom(span x, const HyperResult& fit) {
  if (x.empty()) return false;
  const double observed = x[0];
  const bool singleton_support = observed == 0 ? fit.m == 0 || fit.k == 0 :
      (fit.m == fit.N && fit.k == observed) || (fit.k == fit.N && fit.m == observed);
  return singleton_support && std::all_of(x.begin(), x.end(), [&](double v) {
    return v == observed;
  });
}

// Exact ties of a returned estimate (not the one-coordinate Tie status).
// 1. m and k both free: the pmf is symmetric in (m, k), so a returned m != k
//    ties with (k, m) at the same N.
// 2. Constant sample c with m and k both free: the likelihood is one when the
//    draw is deterministic. N held: (N, N, c) also attains one unless c = N
//    (then m = k = N is the only such point); all free: (N, N, c) for every
//    N >= c. N free with k or m held at s: m = 0 (c = 0) or m = N (c = s) give
//    probability one at every N.
// 3. N free with k (or m) held at 1: the pmf is Bernoulli(m / N), so (2N, 2m)
//    ties with (N, m).
inline void mark_exact_ties(span x, double k, double N, double m, HyperResult& r) {
  if (r.status != HyperStatus::Ok || !std::isfinite(r.m) || !std::isfinite(r.N) || !std::isfinite(r.k)) return;
  const bool free_m = std::isnan(m), free_k = std::isnan(k), free_N = std::isnan(N);
  double lo = std::numeric_limits<double>::infinity(), hi = -lo;
  for (double v : x) { lo = std::min(lo, v); hi = std::max(hi, v); }
  const bool constant = x.size() > 0 && lo == hi;
  int reason = 0;
  if (free_m && free_k) {
    if (r.m != r.k) reason = 1;
    else if (constant && (free_N || N > lo)) reason = 2;
  } else if (free_N && (free_m != free_k)) {
    const double size = free_k ? m : k;
    if (constant && size < kMaxCount && (lo == 0 || lo == size)) reason = 2;
    else if (!constant && size == 1) reason = 3;
  }
  if (reason != 0) { r.unique = false; r.non_unique_reason = reason; }
}
}  // namespace hyper_detail

}  // namespace cppunivariate
#include "explore.hpp"
namespace cppunivariate {

// NaN requests estimation: N held permits either or both m and k free.
inline HyperResult hyper_mle(span x, double k, double N, double m);
inline HyperResult hyper_mle_search(span x, double k, double N, double m) {
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  constexpr double kInf = std::numeric_limits<double>::infinity();
  HyperResult r{N, m, k, kNaN, kNaN, 0, HyperStatus::InvalidInput};
  if (std::isnan(N) && std::isnan(m) && std::isnan(k)) {
    if (x.size() == 0) return r;
    for (double v : x) if (!hyper_detail::is_count(v)) return r;
    const auto c = hyper_detail::tabulate(x);
    if (hyper_detail::minimum_population(c, m, k) > hyper_cert::max_count) {
      r.status = HyperStatus::TooLarge;
      return r;
    }
    if (c.min == c.max) {
      r.N = c.max; r.m = c.max; r.k = c.max; r.logLik = 0;
      r.status = HyperStatus::Ok; return r;
    }
    r.status = HyperStatus::NumericalFailure;
    if(c.max>100000){
      double value=-kInf;
      const auto smallest = static_cast<std::uint64_t>(c.max);
      for (auto size = smallest; size < smallest + 16 && size <= hyper_cert::max_count; ++size) {
        const auto lo = size + smallest - static_cast<std::uint64_t>(c.min);
        for (auto nn = lo; nn < lo + hyper_detail::kSeedPopulations &&
                           nn <= hyper_cert::max_count; ++nn) {
          const auto seed=hyper_mle_search(x,size,nn,kNaN);
          r.iterations+=seed.iterations;
          if (std::isfinite(seed.logLik) && seed.logLik > value) {
            value = seed.logLik;
            r.stop_detail.candidates = {{{seed.m, seed.N, seed.k}, value, value}};
          }
        }
      }
      r.stop_detail=discrete_budget(r.stop_detail);
      return r;
    }
    if(!std::isfinite(c.sum)||c.sum<=0)return r;
    const double mean = c.sum / c.h;
    double poisson = 0;
    for (std::size_t j = 0; j < c.value.size(); ++j)
      poisson += c.count[j] * (c.value[j] * std::log(mean) - mean - libm::lgamma(c.value[j] + 1));
    if (!std::isfinite(poisson)) return r;
    r.stop_detail=discrete_face(StopModel::Pois,{mean},poisson);
    const double margin = 1e-9 * (1 + std::fabs(poisson));
    double best = -kInf;
    HyperResult winner = r;
    int work = 0;
    auto evaluate = [&](double size, double nn) {
      if (work >= hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return false;}
      const HyperResult f = hyper_mle_search(x, size, nn, kNaN);
      work += std::max(1, f.iterations);
      r.iterations = work;
      if(work >= hyper_detail::kGridBudget)r.stop_detail=discrete_budget(r.stop_detail);
      if (work >= hyper_detail::kGridBudget ||
          (f.status != HyperStatus::Ok && f.status != HyperStatus::Tie &&
           f.status != HyperStatus::Unidentified) || !std::isfinite(f.logLik)) return false;
      if (f.logLik > best) {
        best = f.logLik; winner = f;
        r.stop_detail.candidates.erase(std::remove_if(r.stop_detail.candidates.begin(),r.stop_detail.candidates.end(),
          [](const FitCandidate& c){return c.model==StopModel::None;}),r.stop_detail.candidates.end());
        r.stop_detail.candidates.push_back({{f.m,f.N,f.k},f.logLik,f.logLik});
        winner.m = std::min(size, f.m); winner.k = std::max(size, f.m);
      }
      return true;
    };
    auto face = [&](double size) {
      ++work; r.iterations = work;
      if (work >= hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return kNaN;}
      const double p = mean / size;
      double ll = 0;
      for (std::size_t j = 0; j < c.value.size(); ++j)
        ll += c.count[j] * hyper_detail::lbinom_raw(c.value[j], size, p, 1-p);
      return ll;
    };
    // Search a growing rectangle in the smaller size and population. At
    // each population the existing unimodal search profiles the other size.
    const double exploration_sizes = 16;
    if (c.max + exploration_sizes + 256 >= hyper_detail::kMaxCount) return r;
    for (double size = c.max; size < c.max + exploration_sizes; ++size) {
      const double lo = size + c.max - c.min;
      for (double nn = lo; nn < lo + 128; ++nn)
        if (!evaluate(size, nn)) return r;
    }
    // A face at least as good as the candidate prevents a strict certificate.
    // tie records the observed binomial size, or zero for the Poisson face.
    double face_best = poisson, face_size = 0;
    for (double size = c.max; size < c.max + exploration_sizes; ++size) {
      const double b = face(size);
      if (!std::isfinite(b)) return r;
      if (b > face_best) { face_best = b; face_size = size; }
    }
    const double initial_margin = 1e-9 * (1 + std::fabs(face_best));
    if (best <= face_best + initial_margin) {
      r.status = std::fabs(best-face_best) <= initial_margin ? HyperStatus::FaceTie : HyperStatus::FaceUnresolved;
      r.stop_detail=discrete_face(face_size==0?StopModel::Pois:StopModel::Binom,
        face_size==0?std::vector<double>{mean}:std::vector<double>{face_size,mean/face_size},face_best);
      r.stop_detail.candidates.push_back({{winner.m,winner.N,winner.k},best,best});
      r.stop_detail.loglik_upper=INFINITY;
      r.tie = face_size; r.iterations = work; return r;
    }
    // Divide the candidate/Poisson gap between the two corrections. All
    // larger smaller-sizes are covered by the uniform Poisson envelope.
    const double gap = best - poisson - margin;
    if (!(gap > 0)) return r;
    const double den_s = -std::expm1(-gap / (4 * c.sum));
    const double den_n = -std::expm1(-gap / (2 * c.sum));
    if (!(den_s > 0) || !(den_n > 0)) return r;
    const double S = std::max(c.max + 1, std::floor(c.max / den_s) + 2);
    const double n0 = std::max(c.max + 1, std::floor(c.max / den_n) + 2);
    if(S>100000 && std::isfinite(S)){r.stop_detail=discrete_budget(r.stop_detail);return r;}
    if(!std::isfinite(S)||!std::isfinite(n0)||n0>=hyper_detail::kMaxCount)return r;
    // Each smaller-size face has its own, usually much smaller, cutoff.
    // -c_N(s) <= s(s-1)/(2(N-s+1)). Preflight before returning any fit.
    std::vector<double> ends;
    double populations = 0;
    for (double size = c.max; size < S; ++size) {
      const double b = face(size);
      if (!std::isfinite(b)) return r;
      const double face_margin = 1e-9 * (1 + std::fabs(b));
      if (best <= b + face_margin) {
        r.status = std::fabs(best-b) <= face_margin ? HyperStatus::FaceTie : HyperStatus::FaceUnresolved;
        r.stop_detail=discrete_face(StopModel::Binom,{size,mean/size},b);
        r.stop_detail.candidates.push_back({{winner.m,winner.N,winner.k},best,best});r.stop_detail.loglik_upper=INFINITY;
        r.tie = size; r.iterations = work; return r;
      }
      const double d = best - b - face_margin;
      const double cutoff = std::floor(size - 1 + c.h * size * (size - 1) / (2 * d)) + 2;
      const double lo = size + c.max - c.min;
      if (!std::isfinite(cutoff) || cutoff >= hyper_detail::kMaxCount) return r;
      const double end = std::max(lo, cutoff);
      ends.push_back(end);
      populations += end - lo;
      if (populations + work >= hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return r;}
    }
    // For sizes >= S the envelope applies only above n0. Below n0,
    // enumerate the smaller size through its support bound at each N.
    for (double nn = 2*c.max-c.min; nn < n0; ++nn) {
      const double hi = std::floor((nn + c.min) / 2);
      if (hi >= S) populations += hi - S + 1;
      if (populations + work >= hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return r;}
    }
    for (double size = c.max; size < S; ++size) {
      const double lo = size + c.max - c.min;
      for (double nn = lo; nn < ends[static_cast<std::size_t>(size-c.max)]; ++nn)
        if (!evaluate(size, nn)) return r;
    }
    for (double nn = 2*c.max-c.min; nn < n0; ++nn) {
      const double hi = std::floor((nn + c.min) / 2);
      for (double size = S; size <= hi; ++size)
        if (!evaluate(size, nn)) return r;
    }
    winner.iterations = work; winner.status = HyperStatus::Ok;
    return winner;
  }
  // One held sample/population size and both other counts free. The
  // composition profile at each population is found by the existing
  // one-coordinate search. Every population below the tail cutoff is visited.
  if (std::isnan(N) && (std::isnan(k) != std::isnan(m))) {
    const bool held_k = !std::isnan(k);
    const double size = held_k ? k : m;
    if (x.size() == 0 || !hyper_detail::is_count(size)) return r;
    for (double v : x) if (!hyper_detail::is_count(v)) return r;
    const auto c = hyper_detail::tabulate(x);
    r.status = HyperStatus::Infeasible;
    if (c.max > size) return r;
    const auto lower = hyper_detail::minimum_population(c, m, k);
    if (lower > hyper_cert::max_count) {
      r.status = HyperStatus::TooLarge;
      return r;
    }
    // N=size makes the observed count deterministic when the sample is constant.
    if (c.min == c.max) {
      r.N = size; r.m = held_k ? c.max : size;
      r.k = held_k ? size : c.max; r.logLik = 0;
      r.status = HyperStatus::Ok; return r;
    }
    // For size one the entire family is Bernoulli, and p=sum(x)/h is
    // attained exactly by N=h and the free count sum(x).
    if (size == 1 && c.h <= hyper_detail::kMaxCount) {
      r.N = c.h; r.m = held_k ? c.sum : size;
      r.k = held_k ? size : c.sum;
      r.logLik = c.sum * std::log(c.sum/c.h) +
                 (c.h-c.sum) * std::log1p(-c.sum/c.h);
      r.status = HyperStatus::Ok; return r;
    }
    r.status = HyperStatus::NumericalFailure;
    // Explicit work guard also bounds the correction's summation.
    if(size>100000){
      double value=-kInf;
      for (auto nn = lower; nn < lower + 256 && nn <= hyper_cert::max_count; ++nn) {
        const auto seed=hyper_mle_search(x,size,nn,kNaN);r.iterations+=seed.iterations;
        if(std::isfinite(seed.logLik) && seed.logLik>value) {
          value=seed.logLik;r.stop_detail.candidates={{{held_k?seed.m:size,seed.N,held_k?size:seed.m},value,value}};
        }
      }
      r.stop_detail=discrete_budget(r.stop_detail);
      return r;
    }
    if(size<1)return r;
    const double p = c.sum / (c.h * size);
    double face = 0;
    for (std::size_t j = 0; j < c.value.size(); ++j)
      face += c.count[j] * hyper_detail::lbinom_raw(c.value[j], size, p, 1-p);
    if (!std::isfinite(face)) return r;
    r.stop_detail=discrete_face(StopModel::Binom,{size,p},face);
    const double margin = 1e-9 * (1 + std::fabs(face));
    double best = -kInf;
    HyperResult winner = r;
    int work = 0;
    bool face_tie = false;
    auto evaluate = [&](double nn) {
      const HyperResult f = hyper_mle_search(x, size, nn, kNaN);
      work += std::max(1, f.iterations);
      if ((f.status != HyperStatus::Ok && f.status != HyperStatus::Tie &&
           f.status != HyperStatus::Unidentified) || !std::isfinite(f.logLik)) return false;
      if (f.logLik > best) { best = f.logLik; winner = f;
        r.stop_detail.candidates.erase(std::remove_if(r.stop_detail.candidates.begin(),r.stop_detail.candidates.end(),
          [](const FitCandidate& c){return c.model==StopModel::None;}),r.stop_detail.candidates.end());
        r.stop_detail.candidates.push_back({{held_k?f.m:size,f.N,held_k?size:f.m},f.logLik,f.logLik}); }
      if (std::fabs(f.logLik-face) <= margin) face_tie = true;
      return true;
    };
    const double lo = static_cast<double>(lower);
    const double exploratory_end = lo + 255;
    if (exploratory_end >= hyper_detail::kMaxCount) return r;
    for (double nn = lo; nn <= exploratory_end; ++nn)
      if (!evaluate(nn)) return r;
    if (best <= face + margin) {
      r.stop_detail=discrete_face(StopModel::Binom,{size,p},face);
      r.stop_detail.candidates.push_back({{held_k?winner.m:size,winner.N,held_k?size:winner.m},best,best});r.stop_detail.loglik_upper=INFINITY;
      r.status = face_tie ? HyperStatus::FaceTie : HyperStatus::FaceUnresolved;
      r.iterations = work; return r;
    }
    auto correction = [&](double nn) {
      double s = 0;
      for (double j = 1; j < size; ++j) s -= std::log1p(-j/nn);
      return c.h * s;
    };
    double end = std::max(lo, 1.0);
    while (face + correction(end) >= best - margin) {
      if (end >= hyper_detail::kMaxCount / 2) return r;
      end *= 2;
    }
    double left = lo;
    while (end - left > 1) {
      const double mid = left + std::floor((end-left)/2);
      if (face + correction(mid) < best-margin) end = mid; else left = mid;
    }
    if (end-lo > hyper_detail::kGridBudget / 4){r.stop_detail=discrete_budget(r.stop_detail);return r;}
    for (double nn = lo; nn < end; ++nn) {
      if(work>=hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return r;}
      else if(!evaluate(nn))return r;
    }
    if (work >= hyper_detail::kGridBudget){r.stop_detail=discrete_budget(r.stop_detail);return r;}
    if (held_k) r = winner;
    else { r = winner; r.k = winner.m; r.m = size; }
    r.iterations = work; r.status = HyperStatus::Ok;
    return r;
  }
  if (std::isnan(k) && std::isnan(m) && !std::isnan(N)) {
    if (x.size() == 0 || !hyper_detail::is_count(N)) return r;
    for (double v : x) if (!hyper_detail::is_count(v)) return r;
    const auto c = hyper_detail::tabulate(x);
    r.status = HyperStatus::Infeasible;
    const auto population = static_cast<std::uint64_t>(N);
    const auto minimum = hyper_detail::minimum_population(c, m, k);
    if (minimum > population) return r;
    const auto smallest = static_cast<std::uint64_t>(c.max);
    const auto lo = static_cast<std::uint64_t>(c.min);
    r.status = HyperStatus::NumericalFailure;
    if (c.min == c.max) {
      r.m = c.max; r.k = c.max == 0 ? 0 : N; r.logLik = 0;
      r.status = HyperStatus::Ok;
      return r;
    }
    const auto width = static_cast<CPPUNIV_EXTENDED_REAL>(population - minimum + 1);
    if (width * (width + 1) > hyper_detail::kGridBudget) {
      // The full grid does not fit in the budget. Profile one design instead.
      const auto found = hyper_detail::Explorer(c, kNaN, N).run();
      r.iterations = found.evaluations;
      r.stop_detail = discrete_budget(r.stop_detail);
      if (!std::isfinite(found.best.loglik)) return r;
      const auto [low, high] = std::minmax(found.best.urn.m, found.best.urn.k);
      r.m = static_cast<double>(low);
      r.k = static_cast<double>(high);
      r.logLik = found.best.loglik;
      r.status = HyperStatus::Ok;
      r.certified = false;
      return r;
    }
    CPPUNIV_EXTENDED_REAL best = -kInf;
    // The existing grid visits both orientations. Retain the two highest
    // unordered designs during its first pass to detect an unresolved orbit
    // comparison even when the selected vector lies on the diagonal.
    struct Orbit {
      double m = 0, k = 0;
      CPPUNIV_EXTENDED_REAL loglik = -maxset_inf;
    };
    Orbit best_orbit, runner;
    const bool compare_orbits = c.min != c.max;
    for (int pass = 0; pass < 2; ++pass) {
      for (auto mm = smallest; mm <= population - smallest + lo; ++mm) {
        for (auto kk = smallest; kk <= population - mm + lo; ++kk) {
          const auto ll = hyper_detail::fit_loglik(c, {population, mm, kk});
          ++r.iterations;
          if (!std::isfinite(ll)) return r;
          if (pass == 0) {
            best = std::max(best, ll);
            if (compare_orbits && mm <= kk) {
              const Orbit current{static_cast<double>(mm), static_cast<double>(kk), ll};
              if (current.loglik > best_orbit.loglik) {
                runner = best_orbit;
                best_orbit = current;
              } else if (current.loglik > runner.loglik) {
                runner = current;
              }
            }
          } else if (hyper_detail::grid_tied(ll, best)) {
            r.m = mm; r.k = kk; r.logLik = static_cast<double>(ll);
            r.status = HyperStatus::Ok;
            if (compare_orbits && std::isfinite(runner.loglik) &&
                hyper_detail::grid_tied(runner.loglik, best_orbit.loglik)) {
              r.unique = false;
              r.uniqueness_known = false;
              const auto& other = std::min(mm, kk) == best_orbit.m &&
                                  std::max(mm, kk) == best_orbit.k ? runner : best_orbit;
              const double other_loglik = static_cast<double>(other.loglik);
              r.stop_detail.candidates.push_back({{other.m, N, other.k}, other_loglik, other_loglik});
            }
            return r; // lexicographic (m, N, k) traversal
          }
        }
      }
    }
    return r;
  }
  // The hypergeometric mass is symmetric in m and k. Reuse the exact
  // bounded composition search when both population parameters are held.
  if (std::isnan(k) && !std::isnan(N) && !std::isnan(m)) {
    HyperResult swapped = hyper_mle_search(x, m, N, kNaN);
    r = swapped;
    r.maximizers = {}; // Rebuild the set after restoring the public count order.
    r.m = m;
    r.k = swapped.m;
    return r;
  }
  const bool estimate_N = std::isnan(N), estimate_m = std::isnan(m);
  if (x.size() == 0 || !hyper_detail::is_count(k) ||
      (!estimate_N && !hyper_detail::is_count(N)) ||
      (!estimate_m && !hyper_detail::is_count(m))) {
    return r;
  }
  for (double v : x) {
    if (!hyper_detail::is_count(v)) return r;
  }
  if (!estimate_N && (k > N || (!estimate_m && m > N))) return r;
  if (estimate_N && estimate_m) {
    r.status = HyperStatus::BothFree;
    return r;
  }
  const hyper_detail::Counts c = hyper_detail::tabulate(x);
  r.status = HyperStatus::Infeasible;
  if (c.max > k || (!estimate_m && c.max > m)) return r;

  if (!estimate_N && !estimate_m) {
    if (c.min < k - (N - m)) return r;
    r.status = HyperStatus::Ok;
  } else if (estimate_m) {
    const double lo = c.max, hi = N - k + c.min;
    if (hi < lo) return r;
    if (k == 0.0 && lo < hi) {
      r.m = lo;
      r.tie = hi;
      r.status = HyperStatus::Unidentified;
    } else {
      const hyper_detail::Peak p = hyper_detail::unimodal_peak(
          lo, hi, false,
          [&](double t) { return hyper_detail::increment_m(c, N, k, t); });
      r.m = p.at;
      r.tie = p.tie;
      r.iterations = p.evaluations;
      r.status = std::isnan(p.tie) ? HyperStatus::Ok : HyperStatus::Tie;
    }
  } else {
    const auto lo_exact = hyper_detail::minimum_population(c, m, k);
    if (lo_exact > hyper_cert::max_count) {
      r.status = HyperStatus::TooLarge;
      return r;
    }
    const double lo = static_cast<double>(lo_exact);
    if (c.sum == 0.0 && (m == 0.0 || k == 0.0)) {
      r.N = lo;
      if (lo == hyper_detail::kMaxCount) {
        r.status = HyperStatus::Ok;
      } else {
        r.tie = kInf;
        r.status = HyperStatus::Unidentified;
      }
    } else if (c.sum == 0.0) {
      r.N = kInf;
      r.logLik = 0.0;
      r.stop_detail=discrete_point(0);r.status = HyperStatus::AllZero;
      return r;
    } else {
      const hyper_detail::Peak p = hyper_detail::unimodal_peak(
          lo, hyper_detail::kMaxCount, true,
          [&](double t) { return hyper_detail::increment_N(c, m, k, t); });
      r.iterations = p.evaluations;
      if (p.too_large) {
        r.status = HyperStatus::TooLarge;
        return r;
      }
      r.N = p.at;
      r.tie = p.tie;
      r.status = std::isnan(p.tie) ? HyperStatus::Ok : HyperStatus::Tie;
    }
  }
  r.logLik = hyper_detail::fit_loglik(c, {static_cast<std::uint64_t>(r.N),
      static_cast<std::uint64_t>(r.m), static_cast<std::uint64_t>(r.k)});
  if (!std::isfinite(r.logLik)) r.status = HyperStatus::NumericalFailure;
  return r;
}

namespace hyper_detail {

inline HyperResult new_fit(hyper_cert::Urn u, int work, double ll) {
  return {static_cast<double>(u.N), static_cast<double>(u.m), static_cast<double>(u.k),
          ll, NAN, work, HyperStatus::Ok};
}

inline std::optional<HyperResult> finite_fit(const Counts& c, hyper_cert::Scan& scan,
                                            bool reflect, bool transpose) {
  if (scan.capacity || scan.winners.empty()) return {};
  auto winners = scan.winners;
  const auto size = winners.size();
  for (std::size_t j = 0; j < size; ++j) {
    auto u = winners[j];
    std::swap(u.m, u.k);
    if (transpose) winners[j] = u;
    if (reflect && u.m != u.k) winners.push_back(u);
  }
  if (winners.size() > 12) return {};
  std::sort(winners.begin(), winners.end());
  const double ll = fit_loglik(c, winners.front());
  if (!std::isfinite(ll)) return {};
  auto result = new_fit(winners.front(), scan.work, ll);
  result.unique = winners.size() == 1;
  if (result.unique) return result;
  auto& set = result.maximizers;
  set.dimension = 3;
  std::array<Point, 4> points;
  for (std::size_t offset = 0; offset < winners.size(); offset += points.size()) {
    const auto length = std::min(points.size(), winners.size() - offset);
    for (std::size_t j = 0; j < length; ++j) {
      const auto& u = winners[offset + j];
      points[j] = {{{static_cast<double>(u.m), static_cast<double>(u.N),
                     static_cast<double>(u.k)}}, {}};
    }
    if (set.add_points({points.data(), length}) != MaxsetStatus::Ok) return {};
  }
  return result;
}

inline std::optional<HyperResult> saturation(const hyper_cert::Sample& sample,
                                             double k, double N, double m) {
  const auto& x = sample.value;
  if (x.size() != 2 || x[1] - x[0] != 1 || !sample.n || sample.n > hyper_cert::max_count)
    return {};
  const auto z = sample.frequency[0], o = sample.frequency[1];
  const double ll = z * std::log(static_cast<double>(z) / sample.n) +
                    o * std::log(static_cast<double>(o) / sample.n);
  const bool free_N = std::isnan(N), free_m = std::isnan(m), free_k = std::isnan(k);
  if (x[0] == 0) {
    const auto g = std::gcd(o, z);
    const auto numerator = o / g, denominator = sample.n / g;
    if (free_N && free_m && free_k) {
      auto result = new_fit({denominator, 1, numerator}, 0, ll);
      result.unique = false;
      result.tie = 1; // the tied binomial size
      auto& set = result.maximizers;
      set.dimension = 3;
      const auto positive = interval(1, maxset_count, true, true, true);
      for (const std::uint8_t driver : {0, 2}) {
        Relation ray;
        ray.form = RelationForm::CountRatio;
        ray.driver = driver;
        ray.dependent = 1;
        ray.axes = {positive, positive, positive};
        ray.axes[2 - driver] = fixed(1, true);
        ray.level.numerator = numerator;
        ray.level.denominator = denominator;
        if (set.add_relation(ray) != MaxsetStatus::Ok) return {};
      }
      return result;
    }
    if (!free_N && free_m && free_k) {
      const auto population = static_cast<std::uint64_t>(N);
      if (population % denominator) return {};
      const auto other = (population / denominator) * numerator;
      auto result = new_fit({population, 1, other}, 0, ll);
      if (other == 1) return result;
      const std::array<Point, 2> points{{{{{1, N, static_cast<double>(other)}}, {}},
                                         {{{static_cast<double>(other), N, 1}}, {}}}};
      result.unique = false;
      result.maximizers.dimension = 3;
      if (result.maximizers.add_points({points.data(), points.size()}) != MaxsetStatus::Ok)
        return {};
      return result;
    }
    if (free_N && (free_m != free_k)) {
      const auto held = static_cast<std::uint64_t>(free_m ? k : m);
      if (held == 1 || held % numerator ||
          held / numerator > hyper_cert::max_count / denominator) return {};
      const auto population = (held / numerator) * denominator;
      return new_fit({population, free_m ? 1 : held, free_m ? held : 1}, 0, ll);
    }
    return {};
  }
  // With positive lower endpoint the support forces N-1 as the larger
  // design. The observed lower-cell share must be exactly x[1] / N.
  const auto g = std::gcd(z, sample.n), denominator = z / g;
  if (x[1] % denominator || x[1] / denominator > hyper_cert::max_count / (sample.n / g))
    return {};
  const auto population = (x[1] / denominator) * (sample.n / g);
  if (population <= x[1]) return {};
  auto result = new_fit({population, x[1], population - 1}, 0, ll);
  std::array<Point, 2> points;
  const double small = result.m, large = result.k;
  std::size_t length = 0;
  for (const double first : {small, large}) {
    const double second = first == small ? large : small;
    if ((!free_N && N != result.N) || (!free_m && m != first) || (!free_k && k != second))
      continue;
    if (length && first == second) break;
    points[length++] = {{{first, result.N, second}}, {}};
  }
  if (!length) return {};
  result.m = points[0].estimate.values[0];
  result.k = points[0].estimate.values[2];
  result.unique = length == 1;
  if (!result.unique) {
    result.maximizers.dimension = 3;
    if (result.maximizers.add_points({points.data(), length}) != MaxsetStatus::Ok) return {};
  }
  return result;
}

struct Attempt {
  span observations;
  const Counts& counts;
  hyper_cert::Sample sample;
  hyper_cert::Scan scan;
  std::vector<hyper_cert::SliceEvidence> slices;
  std::uint64_t held_profiled_through = 0;
  std::uint64_t poisson_from = 0;
  hyper_cert::Height poisson_face;
  bool finite_closed = false;
  std::optional<HyperResult> exploratory;

  Attempt(span observations, const Counts& counts, bool ordinary)
      : observations(observations), counts(counts),
        sample(counts.value, counts.count, counts.h), scan(sample, ordinary) {}
};

inline StopDetail face_detail(const Counts& c, const hyper_cert::Sample& x,
                              const hyper_cert::Height& face) {
  const bool binomial = face.kind == hyper_cert::Kind::Binomial;
  const double mean = static_cast<double>(x.total) / x.n, size = face.urn.k;
  const auto trials = x.n * face.urn.k;
  const double p = binomial ? static_cast<double>(x.total) / trials : 0;
  const double q = binomial ? static_cast<double>(trials - x.total) / trials : 0;
  double ll = 0;
  for (std::size_t j = 0; j < c.value.size(); ++j)
    ll += c.count[j] * (binomial ? lbinom_raw(c.value[j], size, p, q)
        : c.value[j] * std::log(mean) - mean - libm::lgamma(c.value[j] + 1));
  return discrete_face(binomial ? StopModel::Binom : StopModel::Pois,
      binomial ? std::vector<double>{size, p} : std::vector<double>{mean}, ll);
}

inline std::optional<HyperResult> exact_fit(Attempt& attempt, double k, double N, double m) {
  const auto& c = attempt.counts;
  const auto& x = attempt.sample;
  auto& scan = attempt.scan;
  const bool free_N = std::isnan(N), free_m = std::isnan(m), free_k = std::isnan(k);
  const int free = int(free_N) + int(free_m) + int(free_k);
  if ((!free_m && m < c.max) || (!free_k && k < c.max) ||
      (!free_N && (c.max > N || (!free_m && m > N) || (!free_k && k > N)))) return {};
  if (free_N && minimum_population(c, m, k) > hyper_cert::max_count)
    return HyperResult{N, m, k, NAN, NAN, 0, HyperStatus::TooLarge};
  if (free >= 2)
    if (auto fit = saturation(x, k, N, m)) return fit;
  const auto lo = x.value.front(), hi = x.value.back();
  if (free == 1) {
    if ((!free_m && m == 0) || (!free_k && k == 0) || hi == 0) return {};
    const bool transpose = free_k;
    hyper_cert::Urn u{free_N ? 0 : static_cast<std::uint64_t>(N),
                     free_m || transpose ? 0 : static_cast<std::uint64_t>(m),
                     static_cast<std::uint64_t>(transpose ? m : k)};
    bool tied;
    if (free_N) {
      const auto lower = u.m + u.k - lo;
      auto upper = lower;
      for (std::uint64_t step = 1; ; step *= 2) {
        u.N = std::min(lower + step, hyper_cert::max_count + 1);
        const int sign = scan.adjacent(u, true);
        if (sign == hyper_cert::undecided) return {};
        if (sign <= 0) {
          upper = u.N;
          if (upper > hyper_cert::max_count) {
            if (sign == 0) return {};
            --upper;
          }
          break;
        }
        if (u.N > hyper_cert::max_count)
          return HyperResult{N, m, k, NAN, NAN, scan.adjacent_evaluations, HyperStatus::TooLarge};
      }
      if (!scan.peak(u, true, lower, upper, tied)) return {};
    } else {
      const auto upper = u.N - u.k + lo;
      if (hi > upper || !scan.peak(u, false, hi, upper, tied)) return {};
    }
    const auto upper_tie = free_N ? u.N + 1 : u.m + 1;
    if (transpose) std::swap(u.m, u.k);
    const double ll = fit_loglik(c, u);
    if (!std::isfinite(ll)) return {};
    auto fit = new_fit(u, scan.adjacent_evaluations, ll);
    if (tied) {
      fit.status = HyperStatus::Tie;
      fit.unique = false;
      fit.tie = static_cast<double>(upper_tie);
      auto next = u;
      if (free_N) ++next.N;
      if (free_m) ++next.m;
      if (free_k) ++next.k;
      std::array<Point, 2> points{{{{{fit.m, fit.N, fit.k}}, {}},
          {{{static_cast<double>(next.m), static_cast<double>(next.N), static_cast<double>(next.k)}}, {}}}};
      fit.maximizers.dimension = 3;
      if (fit.maximizers.add_points({points.data(), points.size()}) != MaxsetStatus::Ok) return {};
    }
    return fit;
  }
  if (lo == hi) return {}; // the existing support calculation handles all atoms
  if (!free_N) {
    const auto nn = static_cast<std::uint64_t>(N);
    for (auto s = hi; 2 * s <= nn + lo; ++s) {
      if (!scan.profile(nn, s, true)) return {};
      attempt.held_profiled_through = s;
    }
    return finite_fit(c, scan, true, false);
  }
  if (!x.exact_total) return {};
  const auto escape = [&](const hyper_cert::Height& face) -> HyperResult {
    auto fit = new_fit({}, scan.work, NAN);
    fit.status = HyperStatus::Limit;
    fit.N = fit.k = fit.m = NAN;
    fit.tie = face.urn.k;
    fit.stop_detail = face_detail(c, x, face);
    if (scan.charge(hi)) {
      hyper_cert::Bounds factorial, shift;
      std::uint64_t end = 1;
      for (std::size_t j = 0; j < x.value.size(); ++j) {
        while (end < x.value[j])
          factorial = hyper_cert::add(factorial, scan.log_integer(++end));
        shift = hyper_cert::add(shift, hyper_cert::scale(factorial, c.count[j]));
      }
      const auto loglik = hyper_cert::sub(face.log, shift);
      fit.stop_detail.loglik_lower = loglik.lo;
      fit.stop_detail.loglik_upper = loglik.hi;
    }
    if (scan.have_best) {
      const auto& u = scan.best.urn;
      const double witness = fit_loglik(c, u);
      const double mark = static_cast<double>(free_k && !free_m ? u.k : u.m);
      const double draw = static_cast<double>(free_k && !free_m ? u.m : u.k);
      fit.stop_detail.candidates.push_back({{mark, static_cast<double>(u.N), draw}, witness, witness});
    }
    return fit;
  };
  if (free_N && (free == 3 || (free_m ? k : m) == hi) &&
      hyper_cert::binomial_histogram(scan)) {
    hyper_cert::Height face{hyper_cert::Kind::Binomial, {0, 0, hi}, {}};
    if (scan.height(face)) return escape(face);
    return {};
  }
  if (free == 2) {
    const auto size = static_cast<std::uint64_t>(free_m ? k : m);
    if (size == 1) return {}; // the existing held Bernoulli relation
    hyper_cert::Height face{hyper_cert::Kind::Binomial, {0, 0, size}, {}};
    if (!scan.height(face)) return {};
    const auto tail = hyper_cert::population_tail(x, size);
    if (tail.first.lo <= 0 && tail.first.hi >= 0) {
      // This tail bound cannot give a strict exclusion at a zero slope
      // without a finite urn above the face.
      attempt.exploratory = hyper_mle_search(attempt.observations, k, N, m);
      const auto status = attempt.exploratory->status;
      if (status == HyperStatus::FaceUnresolved || status == HyperStatus::FaceTie) return {};
    }
    attempt.slices.emplace_back();
    if (!hyper_cert::slice(scan, face, face, false, attempt.slices.back())) return {};
    if (!scan.have_best) return escape(face);
    const auto sign = scan.compare(scan.best, face);
    if (sign == hyper_cert::undecided) return {};
    if (sign < 0) return escape(face);
    attempt.finite_closed = true;
    return finite_fit(c, scan, false, free_k);
  }
  const auto poisson = scan.poisson();
  const auto growing = hyper_cert::growing_corner(x);
  const auto corner = growing.size;
  attempt.poisson_from = corner;
  attempt.poisson_face = poisson;
  if (growing.equidispersed && !hyper_cert::equidispersion_preflight(scan, corner, poisson))
    return {};
  hyper_cert::Height face = corner ? poisson : hyper_cert::Height{};
  for (auto s = hi; s <= hyper_cert::max_count; ++s) {
    if (s != hi && (s == corner || hyper_cert::past_designs(x, poisson, face, s) ||
        (scan.have_best && hyper_cert::past_designs(x, poisson, scan.best, s)))) {
      if (!scan.have_best) return escape(face);
      const int sign = scan.compare(scan.best, face);
      if (sign == hyper_cert::undecided) return {};
      if (sign < 0) return escape(face);
      attempt.finite_closed = true;
      return finite_fit(c, scan, true, false);
    }
    hyper_cert::Height current{hyper_cert::Kind::Binomial, {0, 0, s}, {}};
    if (!scan.height(current)) return {};
    const auto relation = corner ? -1 : s == hi ? 1 : scan.compare(current, face);
    if (relation == hyper_cert::undecided) return {};
    if (relation > 0) face = current;
    const auto& target = relation == 0 ? current : face;
    attempt.slices.emplace_back();
    if (!hyper_cert::slice(scan, current, target, true, attempt.slices.back())) return {};
  }
  return {};
}

inline std::optional<hyper_cert::Height> refuting_face(const Attempt& attempt,
    hyper_cert::Urn u, std::uint64_t index) {
  if (attempt.poisson_from && u.k >= attempt.poisson_from) return attempt.poisson_face;
  if (index >= attempt.slices.size()) return {};
  const auto& slice = attempt.slices[index];
  if (slice.tail_start && u.N >= slice.tail_start &&
      slice.tail_target.kind != hyper_cert::Kind::Urn) return slice.tail_target;
  if (u.N > slice.profiled_through) return {};
  // Each prefix comparison is against the best urn across all profiles
  // completed so far, including those in earlier slices.
  for (auto j = attempt.slices.size(); j-- > index;) {
    const auto& prefix = attempt.slices[j];
    if (j > index ? prefix.earlier_below_face || prefix.below_face_through
                  : u.N <= prefix.below_face_through)
      return prefix.prefix_face;
  }
  return {};
}

inline bool use_unscanned_seed(const Attempt& attempt, HyperResult& out) {
  // The large-count fallback is a bounded seed rectangle. Its first
  // sixteen designs can all have lost before the certificate runs out.
  if (attempt.counts.max <= 100000) return false;
  const auto s = attempt.sample.value.back() + attempt.slices.size();
  if (attempt.poisson_from && s >= attempt.poisson_from) return false;
  const auto lo = 2 * s - attempt.sample.value.front();
  hyper_cert::Urn best;
  double height = -INFINITY;
  for (auto N = lo; N < lo + kSeedPopulations && N <= hyper_cert::max_count; ++N) {
    const auto seed = hyper_mle_search(attempt.observations, s, N, NAN);
    out.iterations += seed.iterations;
    if (!std::isfinite(seed.logLik)) continue;
    // Unimodality puts the restricted maximum at s if the free profile
    // peaks below s.
    const auto mark = std::max(s, static_cast<std::uint64_t>(seed.m));
    const hyper_cert::Urn u{N, mark, s};
    const auto ll = mark == seed.m ? seed.logLik : fit_loglik(attempt.counts, u);
    if (std::isfinite(ll) && ll > height) {
      best = u;
      height = static_cast<double>(ll);
    }
  }
  if (!std::isfinite(height)) return false;
  out.m = best.m;
  out.N = best.N;
  out.k = best.k;
  out.logLik = height;
  out.stop_detail = {};
  out.stop_detail.candidates = {{{out.m, out.N, out.k}, height, height}};
  out.stop_detail = discrete_budget(std::move(out.stop_detail));
  out.certified = false;
  return true;
}

inline void retain_comparisons(const Attempt& attempt, HyperResult& out, double k, double N, double m) {
  const auto& scan = attempt.scan;
  const auto& x = attempt.sample;
  if (scan.exhausted && out.status != HyperStatus::TooLarge)
    out.stop_detail = discrete_budget(std::move(out.stop_detail));
  if (out.status != HyperStatus::Ok ||
      !valid_witness(attempt.observations, out.N, out.m, out.k, out.logLik)) return;

  const bool canonical = std::isnan(k) && std::isnan(m);
  const bool transpose = !canonical && std::isnan(k);
  hyper_cert::Urn u{static_cast<std::uint64_t>(out.N), static_cast<std::uint64_t>(out.m),
                   static_cast<std::uint64_t>(out.k)};
  if (transpose || (canonical && u.m < u.k)) std::swap(u.m, u.k);
  const auto index = canonical ? u.k - x.value.back() : 0;
  bool profiled = !std::isnan(N) && u.k <= attempt.held_profiled_through;
  bool finite_refutation = false;
  const auto reject = [&](const hyper_cert::Height& face) {
    if (canonical && std::isnan(N) && use_unscanned_seed(attempt, out)) return;
    out.stop_detail = face_detail(attempt.counts, x, face);
    out.stop_detail.candidates.push_back({{out.m, out.N, out.k}, out.logLik, out.logLik});
    out.stop_detail.loglik_upper = INFINITY;
    out.stop_detail.budget_exhausted = scan.exhausted;
    out.status = HyperStatus::Refuted;
    out.certified = false;
  };
  if (const auto face = refuting_face(attempt, u, index)) {
    reject(*face);
    return;
  }
  if (!scan.have_best) return;
  if (index < attempt.slices.size()) {
    const auto& slice = attempt.slices[index];
    profiled = u.N <= slice.profiled_through;
    finite_refutation = slice.tail_start && u.N >= slice.tail_start;
  }
  // A completed profile has no other winners than those in the retained
  // comparison. If the tie set overflowed, membership remains undetermined.
  if (profiled && !scan.capacity) {
    finite_refutation = std::none_of(scan.winners.begin(), scan.winners.end(),
        [&](const auto& winner) { return !(u < winner) && !(winner < u); });
  }
  if (finite_refutation || attempt.finite_closed) {
    auto winner = scan.best.urn;
    const auto winner_index = canonical ? winner.k - x.value.back() : 0;
    if (const auto face = refuting_face(attempt, winner, winner_index)) {
      reject(*face);
      return;
    }
    if (transpose || canonical) std::swap(winner.m, winner.k);
    const auto height = fit_loglik(attempt.counts, winner);
    if (std::isfinite(height)) {
      out.m = winner.m;
      out.N = winner.N;
      out.k = winner.k;
      out.logLik = static_cast<double>(height);
      out.tie = NAN;
      out.certified = false;
    } else {
      out.status = HyperStatus::NumericalFailure;
    }
  }
}

inline HyperResult exploratory_fit(Attempt& attempt, double k, double N, double m) {
  const auto x = attempt.observations;
  auto out = attempt.exploratory ? std::move(*attempt.exploratory)
                                 : hyper_mle_search(x, k, N, m);
  if (out.status != HyperStatus::FaceUnresolved && out.status != HyperStatus::FaceTie &&
      out.status != HyperStatus::NumericalFailure) return out;
  for (const auto& candidate : out.stop_detail.candidates) {
    if (candidate.model != StopModel::None || candidate.coef.size() != 3) continue;
    const auto mark = candidate.coef[0], population = candidate.coef[1], draws = candidate.coef[2];
    if ((!std::isnan(m) && m != mark) || (!std::isnan(N) && N != population) ||
        (!std::isnan(k) && k != draws) ||
        !valid_witness(x, population, mark, draws, candidate.loglik_lower)) continue;
    if (out.certified || candidate.loglik_lower > out.logLik) {
      out.m = mark;
      out.N = population;
      out.k = draws;
      out.logLik = candidate.loglik_lower;
      out.certified = false;
      out.status = HyperStatus::Ok;
    }
  }
  return out;
}

// The seeded rectangles above start at the smallest designs and can stop far
// from the maximum. Replace their choice by a better urn on the mean ridge,
// and never return an urn that a reachable face beats beyond rounding.
inline void improve_exploration(const Attempt& attempt, HyperResult& out,
                                double k, double N, double m) {
  if (!std::isnan(N) || (!std::isnan(k) && !std::isnan(m)) ||
      !attempt.sample.exact_total || attempt.counts.min == attempt.counts.max) return;
  if (out.status != HyperStatus::Ok && out.status != HyperStatus::Refuted &&
      out.status != HyperStatus::FaceUnresolved && out.status != HyperStatus::FaceTie &&
      out.status != HyperStatus::NumericalFailure) return;
  const bool joint = std::isnan(k) && std::isnan(m);
  const double held = joint ? NAN : std::isnan(k) ? m : k;
  if (!joint && (held < attempt.counts.max || held < 2)) return;
  auto found = Explorer(attempt.counts, held, NAN).run();
  out.iterations += found.evaluations;
  const bool current = out.status == HyperStatus::Ok &&
      valid_witness(attempt.observations, out.N, out.m, out.k, out.logLik);
  auto urn = found.best.urn;
  double height = found.best.loglik;
  if (current && !(height > out.logLik)) {
    urn = {static_cast<std::uint64_t>(out.N), static_cast<std::uint64_t>(out.m),
           static_cast<std::uint64_t>(out.k)};
    height = out.logLik;
  }
  if (!std::isfinite(height)) return;
  // Enclosed heights decide the comparison with the face.
  hyper_cert::Scan scan(attempt.sample);
  hyper_cert::Height finite{hyper_cert::Kind::Urn, urn, {}};
  auto face = found.face_size > 0
      ? hyper_cert::Height{hyper_cert::Kind::Binomial,
                           {0, 0, static_cast<std::uint64_t>(found.face_size)}, {}}
      : scan.poisson();
  int sign = hyper_cert::undecided;
  if ((face.kind == hyper_cert::Kind::Poisson || scan.height(face)) && scan.height(finite))
    sign = hyper_cert::order(finite.log, face.log);
  const double gap = height - found.face;
  const bool level = std::abs(gap) <= 1e-9 * (1 + std::abs(height));
  if (sign == hyper_cert::undecided && !level) sign = gap > 0 ? 1 : -1;
  const double mark = static_cast<double>(!std::isnan(m) ? m : joint ? std::min(urn.m, urn.k)
      : urn.k == held ? urn.m : urn.k);
  const double draw = static_cast<double>(!std::isnan(k) ? k : joint ? std::max(urn.m, urn.k)
      : urn.k == held ? urn.m : urn.k);
  if (sign > 0 && sign != hyper_cert::undecided) {
    if (current && out.logLik == height) return;
    auto retained = std::move(out.stop_detail);
    retained.candidates.erase(std::remove_if(retained.candidates.begin(), retained.candidates.end(),
        [](const FitCandidate& c) { return c.model == StopModel::None; }), retained.candidates.end());
    retained.candidates.push_back({{mark, static_cast<double>(urn.N), draw}, height, height});
    out.stop_detail = std::move(retained);
    out.m = mark; out.N = static_cast<double>(urn.N); out.k = draw; out.logLik = height;
    out.tie = NAN;
    out.status = HyperStatus::Ok;
    out.certified = false;
    return;
  }
  // The certificate may have refuted its urn against a lower face. Its stop
  // stands only when no higher limit is known.
  if (out.status == HyperStatus::Refuted &&
      !(found.face > out.stop_detail.limit_loglik +
          1e-9 * (1 + std::abs(found.face)))) return;
  const bool exhausted = out.stop_detail.budget_exhausted;
  out.stop_detail = face_detail(attempt.counts, attempt.sample, face);
  out.stop_detail.candidates.push_back({{mark, static_cast<double>(urn.N), draw}, height, height});
  out.stop_detail.loglik_upper = INFINITY;
  out.stop_detail.budget_exhausted = exhausted;
  out.certified = false;
  if (level && out.status != HyperStatus::Refuted) {
    // Neither the urn nor the face is ahead by more than rounding: keep the
    // urn as a flagged fit and list the face beside it.
    out.m = mark; out.N = static_cast<double>(urn.N); out.k = draw; out.logLik = height;
    out.tie = NAN;
    out.status = HyperStatus::Ok;
    return;
  }
  out.tie = found.face_size;
  out.status = HyperStatus::Refuted;
}

} // namespace hyper_detail

inline HyperResult hyper_mle(span x, double k, double N, double m) {
  const int free_counts = int(std::isnan(k)) + int(std::isnan(N)) + int(std::isnan(m));
  const bool valid = free_counts > 0 && !x.empty() &&
      std::all_of(x.begin(), x.end(), hyper_detail::is_count) &&
      (std::isnan(k) || hyper_detail::is_count(k)) &&
      (std::isnan(N) || hyper_detail::is_count(N)) &&
      (std::isnan(m) || hyper_detail::is_count(m));
  std::optional<HyperResult> proof;
  HyperResult out;
  if (valid && x.size() <= hyper_cert::max_count) {
    const auto counts = hyper_detail::tabulate(x);
    hyper_detail::Attempt attempt(x, counts, !std::isnan(N));
    proof = hyper_detail::exact_fit(attempt, k, N, m);
    out = proof ? *proof : hyper_detail::exploratory_fit(attempt, k, N, m);
    if (!proof) {
      hyper_detail::retain_comparisons(attempt, out, k, N, m);
      hyper_detail::improve_exploration(attempt, out, k, N, m);
    }
  } else {
    out = hyper_mle_search(x, k, N, m);
  }
  if ((out.status == HyperStatus::Ok || out.status == HyperStatus::Tie ||
       out.status == HyperStatus::Unidentified) &&
      !hyper_detail::valid_witness(x, out.N, out.m, out.k, out.logLik)) {
    out.status = HyperStatus::NumericalFailure;
    out.certified = false;
  }
  if (!proof && (out.status == HyperStatus::Ok || out.status == HyperStatus::Tie) &&
      free_counts > 0 && out.iterations > 0 && !hyper_detail::is_atom(x, out))
    out.certified = false;
  out.singleton_proved=false;
  if (!proof && out.status == HyperStatus::Tie) {
    // Scalar unimodality makes exact adjacent equality a two-point maximum.
    out.uniqueness_known = out.tie <= hyper_detail::kMaxCount &&
        hyper_detail::exact_adjacent_tie(x, out.tie, out, std::isnan(N), std::isnan(k));
    if (out.uniqueness_known) { out.unique = false; out.certified = true; }
  }
  if (!proof) hyper_detail::mark_exact_ties(x, k, N, m, out);
  if (!proof && out.uniqueness_known && (!out.unique || out.status == HyperStatus::Tie ||
                              out.status == HyperStatus::Unidentified) &&
      (out.status == HyperStatus::Ok || out.status == HyperStatus::Tie ||
       out.status == HyperStatus::Unidentified)) {
    auto& set = out.maximizers;
    set.dimension = 3;
    const auto counts = interval(0, maxset_count, true, true, true);
    const auto count = [](double value) { return fixed(value, true); };
    const Box designs{{counts, counts, counts}, {{{0, 1}, {2, 1}}}, 2};
    const double observed = x[0];
    if (hyper_detail::is_atom(x, out)) {
      // The support runs from max(0,m+k-N) to min(m,k). A singleton
      // at zero needs a zero count, and a positive singleton needs a full count.
      auto first = designs;
      auto second = designs;
      if (observed == 0) {
        first.axes[0] = count(0);
        second.axes[2] = count(0);
      } else {
        first.axes[2] = count(observed);
        first.order[first.order_size++] = {1, 0};
        second.axes[0] = count(observed);
        second.order[second.order_size++] = {1, 2};
      }
      set.add_box(first);
      set.add_box(second);
    } else if (out.status == HyperStatus::Tie ||
               out.status == HyperStatus::Unidentified) {
      const std::size_t free = std::isnan(m) ? 0 : (std::isnan(N) ? 1 : 2);
      const Coordinates chosen{{out.m, out.N, out.k}};
      if (out.status == HyperStatus::Tie) {
        // The scalar ratio certificate proves an exact adjacent tie.
        auto other = chosen;
        other.values[free] = out.tie;
        const std::array<Point, 2> points{{{chosen, {}}, {other, {}}}};
        set.add_points({points.data(), points.size()});
      } else {
        auto box = designs;
        for (std::size_t j = 0; j < 3; ++j)
          box.axes[j] = count(chosen.values[j]);
        box.axes[free] = interval(chosen.values[free],
            std::min(out.tie, maxset_count), true, true, true);
        set.add_box(box);
      }
    } else if (out.non_unique_reason == 3) {
      // A one-draw law is Bernoulli, whose maximum fixes its success ratio.
      const auto positive = interval(1, maxset_count, true, true, true);
      Relation ratio;
      ratio.form = RelationForm::CountRatio;
      ratio.dependent = 1;
      ratio.driver = !std::isnan(k) ? 0 : 2;
      ratio.axes = {positive, positive, positive};
      ratio.axes[!std::isnan(k) ? 2 : 0] = count(1);
      ratio.level.numerator = static_cast<std::uint64_t>(!std::isnan(k) ? out.m : out.k);
      ratio.level.denominator = static_cast<std::uint64_t>(out.N);
      set.add_relation(ratio);
    } else {
      // The swap has equal likelihood. Additional orbits can survive the comparison.
      out.uniqueness_known = false;
    }
    if (set.size) {
      std::array<std::optional<double>, maxset_dim> holds{};
      if (!std::isnan(m)) holds[0] = m;
      if (!std::isnan(N)) holds[1] = N;
      if (!std::isnan(k)) holds[2] = k;
      if (set.slice(holds) != MaxsetStatus::Ok) {
        set = {};
        out.uniqueness_known = false;
      }
    }
  }
  if ((proof && out.unique && out.status == HyperStatus::Ok) ||
      (out.maximizers.size && out.maximizers.singleton())) {
    out.maximizers = {};
    out.unique = true;
    out.singleton_proved = true;
    out.status = HyperStatus::Ok;
  }
  if (out.status==HyperStatus::Ok && out.certified && out.unique) {
    // A deterministic sample identifies a singleton when its forced
    // support point and the holds pin both free counts.
    const bool atom = hyper_detail::is_atom(x, out);
    const double size=std::isnan(k)?m:k;
    const bool pinned_atom=atom &&
        ((!std::isnan(N) && x[0]==N) ||
         (std::isnan(N) && std::isfinite(size) &&
          (size==maxset_count || (x[0]>0 && x[0]<size))));
    // An untied scalar integer profile has one crossing.
    out.singleton_proved=out.singleton_proved || free_counts<=1 || pinned_atom;
  }
  return out;
}
}  // namespace cppunivariate

namespace cppunivariate {
inline bool family_point(const HyperResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 3 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]);
}
// hyper_mle returns any family candidate of a FaceTie as an uncertified Ok; a
// FaceTie that survives lists the face alone.
inline bool accurate_point(const HyperResult&, const FitCandidate&) { return false; }
inline FitOutcome outcome(const HyperResult& r) {
  if (r.stop_detail.budget_exhausted && r.status != HyperStatus::Ok &&
      r.status != HyperStatus::Tie && r.status != HyperStatus::Unidentified) return FitOutcome::budget();
  switch (r.status) {
    case HyperStatus::Ok: return !r.uniqueness_known ? FitOutcome::undetermined()
        : !r.unique ? FitOutcome::estimate(r.certified, false)
        : r.singleton_proved ? FitOutcome::singleton(r.certified)
                             : FitOutcome::unknown_cardinality(r.certified);
    case HyperStatus::Tie: return r.uniqueness_known ? FitOutcome::estimate(r.certified, false)
                                                     : FitOutcome::undetermined();
    case HyperStatus::Unidentified: return r.uniqueness_known ? FitOutcome::estimate(r.certified, false)
                                                               : FitOutcome::undetermined();
    case HyperStatus::AllZero: return FitOutcome::limit();
    case HyperStatus::BothFree: return FitOutcome::failure(OutcomeReason::Unsupported);
    case HyperStatus::FaceUnresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case HyperStatus::Limit: return FitOutcome::limit();
    case HyperStatus::FaceTie: return comparison_outcome_of(r);
    case HyperStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case HyperStatus::Infeasible: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case HyperStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case HyperStatus::TooLarge: return FitOutcome::failure(OutcomeReason::Evaluation);
    case HyperStatus::Refuted: return FitOutcome::failure(OutcomeReason::Unresolved);
  }
  return {};
}
} // namespace cppunivariate
