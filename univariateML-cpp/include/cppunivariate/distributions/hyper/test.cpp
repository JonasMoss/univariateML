#include "test_support.hpp"
#include "cppunivariate/distributions/hyper/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"

#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace {

namespace dist = cppunivariate::distributions;

constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();

cppunivariate::span as_span(const std::vector<double> &v) { return {v.data(), v.size()}; }

long double lchoose_ld(double n, double r) {
  return std::lgamma(static_cast<long double>(n) + 1) - std::lgamma(static_cast<long double>(r) + 1) -
         std::lgamma(static_cast<long double>(n - r) + 1);
}

// Independent log-likelihood for brute-force enumeration (small N only).
long double brute_ll(const std::vector<double> &x, double N, double m, double k) {
  long double s = 0;
  for (double v : x) {
    if (v < std::max(0.0, k - (N - m)) || v > std::min(k, m))
      return -std::numeric_limits<long double>::infinity();
    s += lchoose_ld(m, v) + lchoose_ld(N - m, k - v) - lchoose_ld(N, k);
  }
  return s;
}

// Log-likelihood on the whole numbers lo, ..., hi.
struct Grid {
  double lo;
  std::vector<long double> ll;
  long double best;
};

template <typename F>
Grid enumerate(double lo, double hi, F ll) {
  Grid g{lo, {}, -std::numeric_limits<long double>::infinity()};
  for (double t = lo; t <= hi; ++t) {
    g.ll.push_back(ll(t));
    g.best = std::max(g.best, g.ll.back());
  }
  return g;
}

// Maximisers within a relative tolerance of the best value.
std::vector<double> maximisers(const Grid &g, long double tol) {
  std::vector<double> out;
  for (std::size_t i = 0; i < g.ll.size(); ++i)
    if (g.ll[i] >= g.best - tol * (1 + std::fabs(g.best))) out.push_back(g.lo + static_cast<double>(i));
  return out;
}

std::vector<double> draw(dist::StdRng<> &rng, int h, double N, double m, double k) {
  std::vector<double> x;
  for (int i = 0; i < h; ++i) x.push_back(dist::rhyper(rng, m, N, k));
  return x;
}

}  // namespace

TEST_CASE("hyper: golden") {
  const auto g = mltest::load_distribution_golden("hyper");
  const auto r = cppunivariate::hyper_mle(mltest::as_span(g.data), 10, 50, kNaN);
  CHECK(r.status == cppunivariate::HyperStatus::Ok);
  CHECK(r.N == g.estimates.at("N"));
  CHECK(r.m == g.estimates.at("m"));
  CHECK(r.k == g.estimates.at("k"));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_hyper).scale(0));
}

TEST_CASE("hyper: log pmf against independent formulas") {
  for (double N = 0; N <= 30; ++N)
    for (double m = 0; m <= N; ++m)
      for (double k = 0; k <= N; ++k) {
        long double total = 0;
        for (double x = 0; x <= k; ++x) {
          const double l = dist::dhyper(x, m, N, k, true);
          const long double b = brute_ll({x}, N, m, k);
          if (std::isinf(b)) {
            CHECK(std::isinf(l));
          } else {
            CHECK(std::fabs(l - b) <= 1e-13 * (1 + std::fabs(b)));
            total += std::exp(static_cast<long double>(l));
          }
        }
        CHECK(std::fabs(total - 1) < 1e-13);
      }
  // Large arguments: log C(n, r) as a sum of r long-double logarithms.
  auto lchoose_sum = [](double n, double r) {
    long double s = 0;
    for (double j = 0; j < r; ++j) s += std::log((static_cast<long double>(n) - j) / (r - j));
    return s;
  };
  struct Case { double x, N, m, k; };
  for (const Case c : {Case{500, 2e9, 1e9, 1000}, Case{0, 1e9 + 1, 1, 1000},
                       Case{3, 50, 20, 10}, Case{7, 1e15, 3e14, 20}}) {
    const long double want = lchoose_sum(c.m, c.x) + lchoose_sum(c.N - c.m, c.k - c.x) -
                             lchoose_sum(c.N, c.k);
    // This reference subtracts three sums of logarithms. Account for their
    // rounding when long double has only double precision; the resulting
    // bound reflects the reference calculation, not the pmf's accuracy.
    const long double scale = std::fabs(lchoose_sum(c.m, c.x)) +
        std::fabs(lchoose_sum(c.N-c.m, c.k-c.x)) + std::fabs(lchoose_sum(c.N,c.k));
    const long double reference_error = 4 * c.k * std::numeric_limits<long double>::epsilon() * scale;
    CHECK(std::fabs(cppunivariate::hyper_log_pmf(c.x, c.N, c.m, c.k) - want) <=
          1e-13 * (1 + std::fabs(want)) + reference_error);
  }
}

TEST_CASE("hyper: m with known N agrees with enumeration, ties included") {
  dist::StdRng<> rng(20261028);
  int ties = 0;
  for (int rep = 0; rep < 3000; ++rep) {
    const double N = 1 + std::floor(rng.runif(0, 60));
    const double m0 = std::floor(rng.runif(0, N + 1)), k = std::floor(rng.runif(0, N + 1));
    const auto x = draw(rng, 1 + static_cast<int>(rng.runif(0, 8)), N, m0, k);
    const auto fit = cppunivariate::hyper_mle(as_span(x), k, N, kNaN);
    const double lo = *std::max_element(x.begin(), x.end());
    const double hi = N - k + *std::min_element(x.begin(), x.end());
    CAPTURE(N); CAPTURE(m0); CAPTURE(k); CAPTURE(rep);
    if (k == 0) {
      CHECK(fit.status == cppunivariate::HyperStatus::Unidentified);
      CHECK(fit.m == 0);
      CHECK(fit.tie == N);
      continue;
    }
    auto ll = [&](double m) { return brute_ll(x, N, m, k); };
    const Grid grid = enumerate(lo, hi, ll);
    const long double best = grid.best;
    const auto loose = maximisers(grid, 1e-12L);
    const auto tight = maximisers(grid, 1e-15L);
    REQUIRE((fit.status == cppunivariate::HyperStatus::Ok || fit.status == cppunivariate::HyperStatus::Tie));
    CHECK(fit.N == N);
    CHECK(fit.k == k);
    CHECK(std::find(loose.begin(), loose.end(), fit.m) != loose.end());
    CHECK(std::fabs(fit.logLik - best) <= 1e-12 * (1 + std::fabs(best)));
    if (std::numeric_limits<long double>::digits <= std::numeric_limits<double>::digits) {
      // The lgamma-based enumeration cannot reliably distinguish exact ties
      // at 1e-15 in double precision. Check both reported points against its
      // wider numerical envelope; exact tie cases are tested separately.
      if (fit.status == cppunivariate::HyperStatus::Tie) {
        ++ties;
        CHECK(fit.tie == fit.m + 1);
        CHECK(std::find(loose.begin(), loose.end(), fit.tie) != loose.end());
      }
    } else if (tight.size() == 2) {
      ++ties;
      CHECK(fit.status == cppunivariate::HyperStatus::Tie);
      CHECK(fit.m == tight[0]);
      CHECK(fit.tie == tight[1]);
    } else {
      CHECK(tight.size() == 1);
      CHECK(fit.status == cppunivariate::HyperStatus::Ok);
      CHECK(fit.m == tight[0]);
    }
  }
  CHECK(ties > 10);
}

TEST_CASE("hyper: N with known m agrees with enumeration past the certificate") {
  dist::StdRng<> rng(1028);
  int ties = 0, fits = 0;
  for (int rep = 0; rep < 1500; ++rep) {
    const double N0 = 1 + std::floor(rng.runif(0, 40));
    const double m = std::floor(rng.runif(0, N0 + 1)), k = std::floor(rng.runif(0, N0 + 1));
    const auto x = draw(rng, 1 + static_cast<int>(rng.runif(0, 8)), N0, m, k);
    const auto fit = cppunivariate::hyper_mle(as_span(x), k, kNaN, m);
    double sum = 0;
    for (double v : x) sum += v;
    const double lo = m + k - *std::min_element(x.begin(), x.end());
    CAPTURE(N0); CAPTURE(m); CAPTURE(k); CAPTURE(rep);
    if (sum == 0) {
      if (m == 0 || k == 0) {
        CHECK(fit.status == cppunivariate::HyperStatus::Unidentified);
        CHECK(fit.N == lo);
      } else {
        CHECK(fit.status == cppunivariate::HyperStatus::AllZero);
        CHECK(std::isinf(fit.N));
      }
      continue;
    }
    ++fits;
    // Closed-form tail certificate: D(u) < 0 beyond k (m + k) / mean.
    const double h = static_cast<double>(x.size());
    const double cert = std::floor(k * (m + k) * h / sum) + 1;
    const auto counts = cppunivariate::hyper_detail::tabulate(as_span(x));
    if (cert > lo) CHECK(cppunivariate::hyper_detail::increment_N(counts, m, k, cert).value() < 0);
    const double top = 3 * std::max(cert, lo) + 50;
    auto ll = [&](double N) { return brute_ll(x, N, m, k); };
    const Grid grid = enumerate(lo, top, ll);
    const long double best = grid.best;
    const auto loose = maximisers(grid, 1e-12L);
    const auto tight = maximisers(grid, 1e-15L);
    REQUIRE((fit.status == cppunivariate::HyperStatus::Ok || fit.status == cppunivariate::HyperStatus::Tie));
    CHECK(fit.m == m);
    CHECK(std::find(loose.begin(), loose.end(), fit.N) != loose.end());
    CHECK(std::fabs(fit.logLik - best) <= 1e-12 * (1 + std::fabs(best)));
    if (std::numeric_limits<long double>::digits <= std::numeric_limits<double>::digits) {
      // The lgamma-based enumeration cannot reliably distinguish exact ties
      // at 1e-15 in double precision. Check both reported points against its
      // wider numerical envelope; exact tie cases are tested separately.
      if (fit.status == cppunivariate::HyperStatus::Tie) {
        ++ties;
        CHECK(fit.tie == fit.N + 1);
        CHECK(std::find(loose.begin(), loose.end(), fit.tie) != loose.end());
      }
    } else if (tight.size() == 2) {
      ++ties;
      CHECK(fit.status == cppunivariate::HyperStatus::Tie);
      CHECK(fit.N == tight[0]);
      CHECK(fit.tie == tight[1]);
    } else {
      CHECK(tight.size() == 1);
      CHECK(fit.status == cppunivariate::HyperStatus::Ok);
      CHECK(fit.N == tight[0]);
    }
  }
  CHECK(fits > 1000);
  CHECK(ties > 10);
}

TEST_CASE("hyper: Lincoln-Petersen ties, support limits, fixed design") {
  // One observation: L(N) = L(N - 1) at N = m k / x, L(m) = L(m - 1) at
  // m = x (N + 1) / k.
  const std::vector<double> five{5};
  auto n_fit = cppunivariate::hyper_mle(as_span(five), 10, kNaN, 10);
  CHECK(n_fit.status == cppunivariate::HyperStatus::Tie);
  CHECK(n_fit.N == 19);
  CHECK(n_fit.tie == 20);
  auto m_fit = cppunivariate::hyper_mle(as_span(five), 10, 19, kNaN);
  CHECK(m_fit.status == cppunivariate::HyperStatus::Tie);
  CHECK(m_fit.m == 9);
  CHECK(m_fit.tie == 10);
  CHECK(m_fit.logLik == doctest::Approx(dist::dhyper(5, 10, 19, 10, true)).epsilon(1e-14));
  // max(x) = N - k + min(x): a single feasible m.
  const std::vector<double> three{3, 3};
  auto edge = cppunivariate::hyper_mle(as_span(three), 10, 10, kNaN);
  CHECK(edge.status == cppunivariate::HyperStatus::Ok);
  CHECK(edge.m == 3);
  CHECK(edge.logLik == 0);
  // Observations at both support ends.
  const std::vector<double> ends{0, 6, 6, 0, 3};
  auto both = cppunivariate::hyper_mle(as_span(ends), 6, 30, kNaN);
  CHECK(both.status == cppunivariate::HyperStatus::Ok);
  CHECK(both.m >= 6);
  CHECK(both.m <= 24);
  // Every observation equal to k = m: N = m.
  const std::vector<double> full{4, 4, 4};
  auto all_k = cppunivariate::hyper_mle(as_span(full), 4, kNaN, 4);
  CHECK(all_k.status == cppunivariate::HyperStatus::Ok);
  CHECK(all_k.N == 4);
  CHECK(all_k.logLik == 0);
  // Fully specified design: likelihood evaluation only.
  const std::vector<double> y{2, 3, 2};
  auto held = cppunivariate::hyper_mle(as_span(y), 6, 20, 8);
  CHECK(held.status == cppunivariate::HyperStatus::Ok);
  CHECK(held.logLik == doctest::Approx(2 * dist::dhyper(2, 8, 20, 6, true) +
                                       dist::dhyper(3, 8, 20, 6, true)).epsilon(1e-14));
}

TEST_CASE("hyper: escapes, nonidentification and invalid designs") {
  const std::vector<double> zeros{0, 0, 0}, zero{0};
  auto escape = cppunivariate::hyper_mle(as_span(zeros), 3, kNaN, 5);
  CHECK(escape.status == cppunivariate::HyperStatus::AllZero);
  CHECK(std::isinf(escape.N));
  CHECK(escape.logLik == 0);
  auto no_successes = cppunivariate::hyper_mle(as_span(zeros), 4, kNaN, 0);
  CHECK(no_successes.status == cppunivariate::HyperStatus::Unidentified);
  CHECK(no_successes.N == 4);
  CHECK(no_successes.logLik == 0);
  auto no_draws_N = cppunivariate::hyper_mle(as_span(zero), 0, kNaN, 3);
  CHECK(no_draws_N.status == cppunivariate::HyperStatus::Unidentified);
  CHECK(no_draws_N.N == 3);
  auto no_draws_m = cppunivariate::hyper_mle(as_span(zero), 0, 7, kNaN);
  CHECK(no_draws_m.status == cppunivariate::HyperStatus::Unidentified);
  CHECK(no_draws_m.m == 0);
  CHECK(no_draws_m.tie == 7);
  // N = k = 0: the single admissible m.
  CHECK(cppunivariate::hyper_mle(as_span(zero), 0, 0, kNaN).status == cppunivariate::HyperStatus::Ok);
  // All-zero data with N known: m = 0 is attained.
  auto m_zero = cppunivariate::hyper_mle(as_span(zeros), 3, 10, kNaN);
  CHECK(m_zero.status == cppunivariate::HyperStatus::Ok);
  CHECK(m_zero.m == 0);
  CHECK(m_zero.logLik == 0);

  const std::vector<double> y{1, 2};
  CHECK(cppunivariate::hyper_mle(as_span(y), 5, kNaN, kNaN).status == cppunivariate::HyperStatus::Ok);
  const double big = 9007199254740992.0;  // 2^53
  for (double k : {2.5, -1.0, big})
    CHECK(cppunivariate::hyper_mle(as_span(y), k, 10, kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle(as_span(y), 5, big, kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle(as_span(y), 5, 4, kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle(as_span(y), 5, 10, 11).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle(as_span(y), 5, kNaN, 1.5).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle({y.data(), 0}, 5, 10, kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  for (const std::vector<double> &bad : {std::vector<double>{1.5}, std::vector<double>{-1}})
    CHECK(cppunivariate::hyper_mle(as_span(bad), 5, 10, kNaN).status == cppunivariate::HyperStatus::InvalidInput);

  const std::vector<double> four{4}, three{3}, spread{0, 5};
  CHECK(cppunivariate::hyper_mle(as_span(four), 3, 10, kNaN).status == cppunivariate::HyperStatus::Infeasible);
  CHECK(cppunivariate::hyper_mle(as_span(three), 5, kNaN, 2).status == cppunivariate::HyperStatus::Infeasible);
  CHECK(cppunivariate::hyper_mle(as_span(spread), 5, 8, kNaN).status == cppunivariate::HyperStatus::Infeasible);
  CHECK(cppunivariate::hyper_mle(as_span(zero), 5, 10, 8).status == cppunivariate::HyperStatus::Infeasible);
}

TEST_CASE("hyper: large populations stay exact or report TooLarge") {
  namespace hd = cppunivariate::hyper_detail;
  const std::vector<double> x{1, 2, 0, 1};
  const double m = 1e6, k = 1e6;
  const auto fit = cppunivariate::hyper_mle(as_span(x), k, kNaN, m);
  REQUIRE(fit.status == cppunivariate::HyperStatus::Ok);
  const auto c = hd::tabulate(as_span(x));
  // The sign change sits between N and N + 1, near m k / mean(x) = 1e12.
  CHECK(hd::increment_N(c, m, k, fit.N).value() > 0);
  CHECK(hd::increment_N(c, m, k, fit.N + 1).value() <= 0);
  CHECK(std::fabs(fit.N / 1e12 - 1) < 1e-5);
  CHECK(fit.iterations < 200);
  const std::vector<double> one{1};
  CHECK(cppunivariate::hyper_mle(as_span(one), 1099511627776.0, kNaN, 1099511627776.0).status ==
        cppunivariate::HyperStatus::TooLarge);
  const std::vector<double> zero{0};
  CHECK(cppunivariate::hyper_mle(as_span(zero), 10, kNaN, 9007199254740991.0).status ==
        cppunivariate::HyperStatus::TooLarge);
  // An optimum at the last admissible integer still needs its right
  // neighbour checked (2^53 is exact as an internal search sentinel).
  const std::vector<double> cap_data{9007199254740989.0};
  const auto cap_fit = cppunivariate::hyper_mle(as_span(cap_data),
      9007199254740990.0, kNaN, 9007199254740990.0);
  CHECK(cap_fit.status == cppunivariate::HyperStatus::Ok);
  CHECK(cap_fit.N == 9007199254740991.0);
  // Known N near 2^53: the m search is a bisection on an exact interval.
  const auto wide = cppunivariate::hyper_mle(as_span(x), 1000, 9007199254740991.0, kNaN);
  CHECK(wide.status == cppunivariate::HyperStatus::Ok);
  CHECK(hd::increment_m(c, 9007199254740991.0, 1000, wide.m).value() > 0);
  CHECK(hd::increment_m(c, 9007199254740991.0, 1000, wide.m + 1).value() <= 0);
}

TEST_CASE("hyper dpqr: CDF tails, quantile inversion, sampler support") {
  const double N = 40, m = 15, k = 12;
  for (double q = -1; q <= 13; ++q) {
    const double lower = dist::phyper(q, m, N, k, true, false);
    const double upper = dist::phyper(q, m, N, k, false, false);
    CHECK(lower + upper == doctest::Approx(1.0).epsilon(1e-14));
    if (q >= 0 && q <= 12 && lower > 0) {
      CHECK(dist::qhyper(lower, m, N, k, true, false) == q);
      CHECK(dist::qhyper(dist::phyper(q,m,N,k,true,true), m, N, k, true, true) == q);
    }
  }
  CHECK(dist::qhyper(0, m, N, k, true, false) == 0);
  CHECK(dist::qhyper(1, m, N, k, true, false) == 12);
  CHECK(dist::qhyper(0, 35, 40, 12, true, false) == 7);
  CHECK(dist::qhyper(1, 1, 1e15, 1, true, false) == 1);
  CHECK(dist::qhyper(0, 1, 1e15, 1, false, false) == 1);
  CHECK(std::isnan(dist::dhyper(1, 11, 10, 3, false)));
  CHECK(std::isnan(dist::phyper(1, 5, 10, 11, true, false)));
  CHECK(std::isnan(dist::qhyper(1.5, 5, 10, 3, true, false)));
  CHECK(dist::dhyper(2.5, 5, 10, 3, false) == 0);
  dist::StdRng<> rng(7);
  double total = 0;
  for (int i = 0; i < 4000; ++i) {
    const double v = dist::rhyper(rng, m, N, k);
    CHECK(v >= 0);
    CHECK(v <= 12);
    total += v;
  }
  CHECK(total / 4000 == doctest::Approx(k * m / N).epsilon(0.03));
}

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("hyper: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("hyper",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dhyper(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::phyper(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qhyper(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rhyper(rng, p[0], p[1], p[2]); });
}

TEST_CASE("hyper: population size holds and free-N fits return the design coefficient") {
  const std::vector<double> x{1,2,3,2};
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const auto held = cppunivariate::hyper_mle(mltest::as_span(x),5,20,nan);
  CHECK(held.N == 20);
  const auto free = cppunivariate::hyper_mle(mltest::as_span(x),5,nan,8);
  CHECK(free.m == 8);
  CHECK(std::isfinite(free.N));
  CHECK(free.logLik == doctest::Approx(cppunivariate::hyper_mle(
      mltest::as_span(x),5,free.N,8).logLik));
}

TEST_CASE("hyper: README total population validation") {
  cppunivariate::distributions::StdRng<> rng(94);
  for (double N : {3.0, 10.5, double(INFINITY), double(NAN)}) {
    CHECK(std::isnan(cppunivariate::distributions::dhyper(0.5, 4.0, N, 2.0, true)));
    CHECK(std::isnan(cppunivariate::distributions::phyper(0.5, 4.0, N, 2.0, false, true)));
    CHECK(std::isnan(cppunivariate::distributions::qhyper(0.5, 4.0, N, 2.0, false, true)));
    CHECK(std::isnan(cppunivariate::distributions::rhyper(rng, 4.0, N, 2.0)));
  }
}

TEST_CASE("hyper: free draws agree with a complete finite grid") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  for (int N = 1; N <= 20; ++N) for (int m = 0; m <= N; ++m)
    for (int x = 0; x <= m; ++x) {
      const std::vector<double> data{double(x), double(x)};
      const auto fit = cppunivariate::hyper_mle(mltest::as_span(data), nan, N, m);
      double best = -std::numeric_limits<double>::infinity();
      for (int k = x; k <= N - m + x; ++k)
        best = std::max(best, 2 * cppunivariate::hyper_log_pmf(x, N, m, k));
      CHECK(fit.m == m);
      CHECK(fit.N == N);
      CHECK(std::fabs(fit.logLik - best) < 1e-11);
    }
}

TEST_CASE("hyper: held population joint finite grid") {
  for (int N = 2; N <= 18; ++N) for (int a = 0; a <= N; ++a) {
    const std::vector<double> x{double(a), double(std::min(N, a + 2))};
    const auto f = cppunivariate::hyper_mle(mltest::as_span(x), kNaN, N, kNaN);
    long double best = -1e100L;
    for (int m = 0; m <= N; ++m) for (int k = 0; k <= N; ++k) {
      if (x.back() > std::min(m,k) || x.front() < k-(N-m)) continue;
      best = std::max(best, brute_ll(x,N,m,k));
    }
    if (best == -1e100L) { CHECK(f.status == cppunivariate::HyperStatus::Infeasible); continue; }
    CHECK(f.status == cppunivariate::HyperStatus::Ok);
    CHECK(std::fabs(f.logLik-best) < 1e-11);
    CHECK(f.N == N);
    CHECK(f.m == std::floor(f.m)); CHECK(f.k == std::floor(f.k));
  }
  const std::vector<double> x{0,1};
  CHECK(cppunivariate::hyper_mle(mltest::as_span(x),kNaN,10000,kNaN).status==cppunivariate::HyperStatus::Ok);
  CHECK(cppunivariate::hyper_mle(mltest::as_span(x),kNaN,10000,kNaN).certified);
}

// Hyper(N=10,m=5,k=5) is symmetric: F(2)=1/2 exactly.
TEST_CASE("hyper: symmetric lattice median allows adjacent log-half answers") {
  const auto adjacent=[](double x,double lo) {return x==lo || x==lo+1;};
  CHECK(cppunivariate::distributions::qhyper(.31,5,10,5,true,false)==2);
  CHECK(cppunivariate::distributions::qhyper(.31,5,10,5,false,false)==3);

  CHECK(adjacent(cppunivariate::distributions::qhyper(.5,5,10,5,true,false),2));
  CHECK(adjacent(cppunivariate::distributions::qhyper(.5,5,10,5,false,false),2));
  CHECK(adjacent(cppunivariate::distributions::qhyper(-0.6931471805599453,5,10,5,true,true),2));
  CHECK(adjacent(cppunivariate::distributions::qhyper(-0.6931471805599453,5,10,5,false,true),2));
}

TEST_CASE("hyper: certified joint population profiles and unresolved face") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x{2,2,2,3,3,3};
  const auto f = cppunivariate::hyper_mle(mltest::as_span(x),5,nan,nan);
  REQUIRE(f.status == cppunivariate::HyperStatus::Ok);
  double best = -INFINITY;
  for (int N=5; N<=500; ++N) for (int m=0; m<=N; ++m) {
    double ll=0; for (double v:x) ll+=cppunivariate::hyper_log_pmf(v,N,m,5);
    best=std::max(best,ll);
  }
  CHECK(f.logLik == doctest::Approx(best).epsilon(1e-10));
  const auto symmetric = cppunivariate::hyper_mle(mltest::as_span(x),nan,nan,5);
  CHECK(symmetric.status == cppunivariate::HyperStatus::Ok);
  CHECK(symmetric.N == f.N); CHECK(symmetric.k == f.m);
  const std::vector<double> tie{0,1};
  CHECK(cppunivariate::hyper_mle(mltest::as_span(tie),1,nan,nan).status == cppunivariate::HyperStatus::Ok);
  const std::vector<double> spread{0,0,0,5,5,5};
  const auto limit = cppunivariate::outcome(cppunivariate::hyper_mle(mltest::as_span(spread),5,nan,nan));
  CHECK(limit.kind == cppunivariate::OutcomeKind::Limit);
  CHECK(limit.certified);
  const std::vector<double> large{0,1};
  CHECK(cppunivariate::hyper_mle(mltest::as_span(large),100001,nan,nan).status == cppunivariate::HyperStatus::Ok);
  const auto large_fit = cppunivariate::hyper_mle(mltest::as_span(large),100001,nan,nan);
  CHECK(large_fit.certified);
  CHECK(large_fit.N == 200002);
  CHECK(large_fit.m == 1);
}

TEST_CASE("hyper: fully free search, faces and work limit") {
  const std::vector<double> sample{2,2,2,3,3,3};
  const auto fit = cppunivariate::hyper_mle(as_span(sample),kNaN,kNaN,kNaN);
  REQUIRE(fit.status == cppunivariate::HyperStatus::Ok);
  CHECK(fit.logLik == doctest::Approx(6*std::log(0.5)).epsilon(1e-10));
  CHECK(fit.m <= fit.k);
  const std::vector<double> zeros{0,0}, constant{7,7};
  for (const auto &x : {zeros,constant}) {
    const auto f = cppunivariate::hyper_mle(as_span(x),kNaN,kNaN,kNaN);
    CHECK(f.status == cppunivariate::HyperStatus::Ok);
    CHECK(f.logLik == 0);
  }
  const std::vector<double> tie{0,1}, spread{0,0,0,5,5,5};
  const auto t = cppunivariate::hyper_mle(as_span(tie),kNaN,kNaN,kNaN);
  CHECK(t.status == cppunivariate::HyperStatus::Ok);
  CHECK(t.certified);
  CHECK(t.tie == 1);
  const auto s = cppunivariate::hyper_mle(as_span(spread),kNaN,kNaN,kNaN);
  CHECK(cppunivariate::outcome(s).kind == cppunivariate::OutcomeKind::Limit);
  CHECK(s.certified);
  CHECK(s.tie == 0);
  CHECK(s.stop_detail.limit_model == cppunivariate::StopModel::Pois);
  const std::vector<double> large{0,100001};
  // Every urn visited loses to the Poisson limit by 200,000 log units.
  const auto unfinished=cppunivariate::hyper_mle(as_span(large),kNaN,kNaN,kNaN);
  CHECK(cppunivariate::outcome(unfinished).kind == cppunivariate::OutcomeKind::Budget);
  CHECK(unfinished.stop_detail.limit_model == cppunivariate::StopModel::Pois);
  const std::vector<double> invalid{1,1.5}, empty;
  CHECK(cppunivariate::hyper_mle(as_span(invalid),kNaN,kNaN,kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  CHECK(cppunivariate::hyper_mle(as_span(empty),kNaN,kNaN,kNaN).status == cppunivariate::HyperStatus::InvalidInput);
  const std::vector<double> budget{8,8,9,9};
  const auto exhausted = cppunivariate::hyper_mle(as_span(budget),kNaN,kNaN,kNaN);
  CHECK(exhausted.status == cppunivariate::HyperStatus::Ok);
  CHECK(exhausted.certified);
  CHECK(exhausted.iterations == 0);
  CHECK(std::isfinite(exhausted.logLik));
}

TEST_CASE("hyper: fully free seeded fits match independent population grids") {
  dist::StdRng<> rng(12112);
  for (int rep=0; rep<3; ++rep) {
    const auto x = draw(rng,40,4,2,3);
    const auto fit = cppunivariate::hyper_mle(as_span(x),kNaN,kNaN,kNaN);
    REQUIRE(fit.status == cppunivariate::HyperStatus::Ok);
    int n1=0, n2=0;
    for (double v : x) { if (v==1) ++n1; else if (v==2) ++n2; }
    REQUIRE(n1>0); REQUIRE(n2>0);
    const std::vector<double> one{1}, two{2};
    long double best = -std::numeric_limits<long double>::infinity();
    for (int N=2; N<=200; ++N) for (int m=2; m<=N; ++m)
      for (int k=m; k<=N-m+1; ++k) {
        const long double ll = n1*brute_ll(one,N,m,k)+n2*brute_ll(two,N,m,k);
        best = std::max(best,ll);
      }
    CHECK(fit.logLik == doctest::Approx(static_cast<double>(best)).epsilon(1e-9));
  }
}

TEST_CASE("hyper: structured stop payloads") {
  const std::vector<double> x{0,0,0,0,0,5};
  const auto r=cppunivariate::hyper_mle({x.data(),x.size()},5,NAN,NAN);
  REQUIRE(r.stop_detail.limit_model==cppunivariate::StopModel::Binom);
  REQUIRE(r.stop_detail.limit_coef.size()==2);
  CHECK(std::isfinite(r.stop_detail.limit_loglik));
  CHECK(r.stop_detail.candidates.size()>=2);
  CHECK(r.stop_detail.loglik_upper >= r.stop_detail.limit_loglik);
  CHECK(r.stop_detail.loglik_upper - r.stop_detail.limit_loglik < 1e-10);
}

TEST_CASE("hyper: zero-count escape has a point-mass witness") {
  const std::vector<double> x{0,0};
  const auto r=cppunivariate::hyper_mle({x.data(),x.size()},2,NAN,3);
  REQUIRE(r.status==cppunivariate::HyperStatus::AllZero);
  REQUIRE(r.stop_detail.limit_coef.size()==1);
  CHECK(r.stop_detail.limit_coef[0]==0);
  CHECK(r.stop_detail.limit_loglik==0);
}

TEST_CASE("hyper: explicit exploratory-work preflight has an empty budget payload") {
  const std::vector<double> x{0,100001};
  const auto r=cppunivariate::hyper_mle({x.data(),x.size()},NAN,NAN,NAN);
  CHECK(r.status==cppunivariate::HyperStatus::Refuted);
  CHECK_FALSE(r.certified);
  CHECK(r.stop_detail.budget_exhausted);
  CHECK_FALSE(r.stop_detail.candidates.empty());
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("hyper: certified growing-population escapes preserve either held count") {
  const std::vector<double> x{0,0,0,5,5,5};
  const auto f=cppunivariate::hyper_mle({x.data(),x.size()},5,NAN,NAN);
  const auto g=cppunivariate::hyper_mle({x.data(),x.size()},NAN,NAN,5);
  REQUIRE(cppunivariate::outcome(f).kind==cppunivariate::OutcomeKind::Limit);
  REQUIRE(cppunivariate::outcome(g).kind==cppunivariate::OutcomeKind::Limit);
  CHECK(f.certified);CHECK(g.certified);
  CHECK(f.stop_detail.limit_coef[0]==5);CHECK(g.stop_detail.limit_coef[0]==5);
  CHECK(f.stop_detail.limit_loglik==g.stop_detail.limit_loglik);
  const auto& candidate=g.stop_detail.candidates.back();
  REQUIRE(candidate.coef.size()==3);
  CHECK(candidate.coef[0]==5);
  double ll=0;for(double v:x)ll+=cppunivariate::hyper_log_pmf(v,candidate.coef[1],candidate.coef[0],candidate.coef[2]);
  CHECK(candidate.loglik_lower==doctest::Approx(ll).epsilon(1e-10));
}

TEST_CASE("hyper: small upper tail inverse retains requested tail") {
 CHECK(cppunivariate::distributions::qhyper(-69.07755278982137,5,1e8,5,false,true)==4);
}

TEST_CASE("hyper: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("hyper",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::phyper(x,t[0], t[1], t[2],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qhyper(x,t[0], t[1], t[2],l,g);});
}

TEST_CASE("hyper: rational jump ties") {
  // Expected indices computed with Fraction in 2026-11-13-qtie-data/exact.py.
  CHECK(cppunivariate::distributions::qhyper(0.003968253968253968,5.0,10.0,5.0,true,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-5.529429087511423,5.0,10.0,5.0,true,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.996031746031746,5.0,10.0,5.0,false,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-0.00397614837963942,5.0,10.0,5.0,false,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.10317460317460317,5.0,10.0,5.0,true,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-2.2713325494899412,5.0,10.0,5.0,true,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.8968253968253969,5.0,10.0,5.0,false,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-0.10889408823913743,5.0,10.0,5.0,false,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.5,5.0,10.0,5.0,true,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,5.0,10.0,5.0,true,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.5,5.0,10.0,5.0,false,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,5.0,10.0,5.0,false,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.8968253968253969,5.0,10.0,5.0,true,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-0.10889408823913743,5.0,10.0,5.0,true,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.10317460317460317,5.0,10.0,5.0,false,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-2.2713325494899412,5.0,10.0,5.0,false,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.996031746031746,5.0,10.0,5.0,true,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-0.00397614837963942,5.0,10.0,5.0,true,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.003968253968253968,5.0,10.0,5.0,false,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-5.529429087511423,5.0,10.0,5.0,false,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.05,3.0,6.0,3.0,true,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-2.995732273553991,3.0,6.0,3.0,true,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.95,3.0,6.0,3.0,false,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-0.051293294387550536,3.0,6.0,3.0,false,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.5,3.0,6.0,3.0,true,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,3.0,6.0,3.0,true,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.5,3.0,6.0,3.0,false,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,3.0,6.0,3.0,false,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.95,3.0,6.0,3.0,true,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-0.051293294387550536,3.0,6.0,3.0,true,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.05,3.0,6.0,3.0,false,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-2.995732273553991,3.0,6.0,3.0,false,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.0002913752913752914,7.0,14.0,7.0,true,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-8.140898460607852,7.0,14.0,7.0,true,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.9997086247086248,7.0,14.0,7.0,false,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-0.00029141774940318386,7.0,14.0,7.0,false,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.014568764568764568,7.0,14.0,7.0,true,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-4.228875455179707,7.0,14.0,7.0,true,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.9854312354312355,7.0,14.0,7.0,false,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-0.014675931149327292,7.0,14.0,7.0,false,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.14306526806526806,7.0,14.0,7.0,true,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-1.9444543328133324,7.0,14.0,7.0,true,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.8569347319347319,7.0,14.0,7.0,false,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-0.15439352205385787,7.0,14.0,7.0,false,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.5,7.0,14.0,7.0,true,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,7.0,14.0,7.0,true,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.5,7.0,14.0,7.0,false,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,7.0,14.0,7.0,false,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.8569347319347319,7.0,14.0,7.0,true,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-0.15439352205385787,7.0,14.0,7.0,true,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.14306526806526806,7.0,14.0,7.0,false,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-1.9444543328133324,7.0,14.0,7.0,false,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.9854312354312355,7.0,14.0,7.0,true,false)==5);
  CHECK(cppunivariate::distributions::qhyper(-0.014675931149327292,7.0,14.0,7.0,true,true)==5);
  CHECK(cppunivariate::distributions::qhyper(0.014568764568764568,7.0,14.0,7.0,false,false)==5);
  CHECK(cppunivariate::distributions::qhyper(-4.228875455179707,7.0,14.0,7.0,false,true)==5);
  CHECK(cppunivariate::distributions::qhyper(0.9997086247086248,7.0,14.0,7.0,true,false)==6);
  CHECK(cppunivariate::distributions::qhyper(-0.00029141774940318386,7.0,14.0,7.0,true,true)==6);
  CHECK(cppunivariate::distributions::qhyper(0.0002913752913752914,7.0,14.0,7.0,false,false)==6);
  CHECK(cppunivariate::distributions::qhyper(-8.140898460607852,7.0,14.0,7.0,false,true)==6);
  CHECK(cppunivariate::distributions::qhyper(2.0567667626491154e-05,9.0,18.0,9.0,true,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-10.791790247870114,9.0,18.0,9.0,true,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.9999794323323735,9.0,18.0,9.0,false,false)==0);
  CHECK(cppunivariate::distributions::qhyper(-2.0567879143867238e-05,9.0,18.0,9.0,false,true)==0);
  CHECK(cppunivariate::distributions::qhyper(0.0016865487453722747,9.0,18.0,9.0,true,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-6.385071000605861,9.0,18.0,9.0,true,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.9983134512546277,9.0,18.0,9.0,false,false)==1);
  CHECK(cppunivariate::distributions::qhyper(-0.0016879725698323066,9.0,18.0,9.0,false,true)==1);
  CHECK(cppunivariate::distributions::qhyper(0.028342245989304814,9.0,18.0,9.0,true,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-3.5634017962965103,9.0,18.0,9.0,true,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.9716577540106952,9.0,18.0,9.0,false,false)==2);
  CHECK(cppunivariate::distributions::qhyper(-0.028751641452461122,9.0,18.0,9.0,false,true)==2);
  CHECK(cppunivariate::distributions::qhyper(0.1734677087618264,9.0,18.0,9.0,true,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-1.751763813563609,9.0,18.0,9.0,true,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.8265322912381736,9.0,18.0,9.0,false,false)==3);
  CHECK(cppunivariate::distributions::qhyper(-0.190516292625616,9.0,18.0,9.0,false,true)==3);
  CHECK(cppunivariate::distributions::qhyper(0.5,9.0,18.0,9.0,true,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,9.0,18.0,9.0,true,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.5,9.0,18.0,9.0,false,false)==4);
  CHECK(cppunivariate::distributions::qhyper(-0.6931471805599453,9.0,18.0,9.0,false,true)==4);
  CHECK(cppunivariate::distributions::qhyper(0.8265322912381736,9.0,18.0,9.0,true,false)==5);
  CHECK(cppunivariate::distributions::qhyper(-0.190516292625616,9.0,18.0,9.0,true,true)==5);
  CHECK(cppunivariate::distributions::qhyper(0.1734677087618264,9.0,18.0,9.0,false,false)==5);
  CHECK(cppunivariate::distributions::qhyper(-1.751763813563609,9.0,18.0,9.0,false,true)==5);
  CHECK(cppunivariate::distributions::qhyper(0.9716577540106952,9.0,18.0,9.0,true,false)==6);
  CHECK(cppunivariate::distributions::qhyper(-0.028751641452461122,9.0,18.0,9.0,true,true)==6);
  CHECK(cppunivariate::distributions::qhyper(0.028342245989304814,9.0,18.0,9.0,false,false)==6);
  CHECK(cppunivariate::distributions::qhyper(-3.5634017962965103,9.0,18.0,9.0,false,true)==6);
  CHECK(cppunivariate::distributions::qhyper(0.9983134512546277,9.0,18.0,9.0,true,false)==7);
  CHECK(cppunivariate::distributions::qhyper(-0.0016879725698323066,9.0,18.0,9.0,true,true)==7);
  CHECK(cppunivariate::distributions::qhyper(0.0016865487453722747,9.0,18.0,9.0,false,false)==7);
  CHECK(cppunivariate::distributions::qhyper(-6.385071000605861,9.0,18.0,9.0,false,true)==7);
  CHECK(cppunivariate::distributions::qhyper(0.9999794323323735,9.0,18.0,9.0,true,false)==8);
  CHECK(cppunivariate::distributions::qhyper(-2.0567879143867238e-05,9.0,18.0,9.0,true,true)==8);
  CHECK(cppunivariate::distributions::qhyper(2.0567667626491154e-05,9.0,18.0,9.0,false,false)==8);
  CHECK(cppunivariate::distributions::qhyper(-10.791790247870114,9.0,18.0,9.0,false,true)==8);
}

TEST_CASE("hyper: near-one log tail retains its small complement") {
  // Exact P(X=0)=choose(50,20)/choose(100,20); 400-digit log1p reference.
  CHECK(cppunivariate::distributions::qhyper(-8.7930366634649135e-08,50,100,20,false,true)==0);
}

// Exact ties of grid winners (TASK-214.36). Samples are archive cases of the
// replay-integer report.
TEST_CASE("hyper: grid winners with exact ties are not unique") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  // N held, m and k free (archive 003482): the pmf is symmetric in (m, k).
  const std::vector<double> held{5,5,3,4,5,3,6,6,4,6,3,5};
  const auto a=cppunivariate::hyper_mle(mltest::as_span(held),nan,50,nan);
  CHECK(a.status==cppunivariate::HyperStatus::Ok);
  CHECK(a.m!=a.k);
  CHECK(cppunivariate::outcome(a).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(cppunivariate::outcome(a).unique);
  CHECK(cppunivariate::hyper_log_pmf(5,50,a.m,a.k)==doctest::Approx(cppunivariate::hyper_log_pmf(5,50,a.k,a.m)).epsilon(1e-12));
  // All free (archive 003459).
  const std::vector<double> free_{4,4,5,5,5};
  const auto b=cppunivariate::hyper_mle(mltest::as_span(free_),nan,nan,nan);
  CHECK(b.status==cppunivariate::HyperStatus::Ok);
  CHECK(b.m!=b.k);
  CHECK_FALSE(cppunivariate::outcome(b).unique);
  // Constant sample (archive 003455): (c, c, c) and (N, N, c) have likelihood one.
  const std::vector<double> constant{5,5};
  const auto c=cppunivariate::hyper_mle(mltest::as_span(constant),nan,nan,nan);
  CHECK(c.status==cppunivariate::HyperStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(c).unique);
  CHECK(cppunivariate::hyper_log_pmf(5,6,6,5)==0);
  // N free with k held: a constant sample at 0 or at k (m = 0, or m = N, gives
  // probability one at every N), and sample size one (only m / N enters).
  const std::vector<double> same{5,5,5};
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::hyper_mle(mltest::as_span(same),5,nan,nan)).unique);
  const std::vector<double> bernoulli{0,1,1,0};
  const auto d=cppunivariate::hyper_mle(mltest::as_span(bernoulli),1,nan,nan);
  CHECK(d.status==cppunivariate::HyperStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(d).unique);
  const std::vector<double> below{4,4,4};
  CHECK(cppunivariate::outcome(cppunivariate::hyper_mle(mltest::as_span(below),5,nan,nan)).unique);
  // A one-coordinate fit without a tie stays unique.
  CHECK(cppunivariate::outcome(cppunivariate::hyper_mle(mltest::as_span(held),38,50,nan)).unique);
}

TEST_CASE("hyper: holding the largest design count forces a singleton zero atom") {
  const double bound = cppunivariate::hyper_detail::kMaxCount;
  const std::vector<double> zero(4,0);
  for (const auto& result : {
      cppunivariate::hyper_mle(as_span(zero),bound,kNaN,kNaN),
      cppunivariate::hyper_mle(as_span(zero),kNaN,kNaN,bound),
      cppunivariate::hyper_mle(as_span(zero),bound,kNaN,0),
      cppunivariate::hyper_mle(as_span(zero),0,kNaN,bound)}) {
    const auto o = cppunivariate::outcome(result);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    CHECK(o.unique);
    CHECK(result.N == bound);
    CHECK(std::min(result.m,result.k) == 0);
    CHECK(std::max(result.m,result.k) == bound);
    CHECK(result.logLik == 0);
    CHECK(result.stop_detail.candidates.empty());
  }
}

TEST_CASE("hyper certifies an adjacent tie from cancelling observation ratios") {
  const std::vector<double> x{0, 2};
  for (const auto held : {std::array<double, 2>{2, kNaN},
                          std::array<double, 2>{kNaN, 2}}) {
    const auto result = cppunivariate::hyper_mle(mltest::as_span(x), held[0], 5, held[1]);
    const auto outcome = cppunivariate::outcome(result);
    CHECK(outcome.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(outcome.certified);
    CHECK_FALSE(outcome.unique);
    REQUIRE(result.maximizers.size == 1);
    CHECK(std::holds_alternative<cppunivariate::Points>(result.maximizers.pieces[0].value));
    CHECK(result.tie == 3);
  }
}

TEST_CASE("hyper: complete count-ratio face ties in both orientations") {
  const std::vector<double> x{0, 1, 1, 1};
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
  const auto outcome = cppunivariate::outcome(fit);
  CHECK(outcome.certified);
  CHECK(outcome.uniqueness_known);
  CHECK_FALSE(outcome.unique);
  REQUIRE(fit.maximizers.size == 2);
  for (double j : {1., 17., 1000000.}) {
    CHECK(fit.maximizers.contains({{{1, 4*j, 3*j}}}));
    CHECK(fit.maximizers.contains({{{3*j, 4*j, 1}}}));
    CHECK_FALSE(fit.maximizers.contains({{{1, 4*j+1, 3*j}}}));
  }
  CHECK(fit.logLik == doctest::Approx(std::log(.25) + 3*std::log(.75)));
}

TEST_CASE("hyper: exact held population ties across different design orbits") {
  const std::vector<double> x{0, 1};
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, 3, kNaN);
  const auto outcome = cppunivariate::outcome(fit);
  CHECK(outcome.certified);
  CHECK(outcome.uniqueness_known);
  CHECK_FALSE(outcome.unique);
  CHECK(fit.maximizers.contains({{{1, 3, 1}}}));
  CHECK(fit.maximizers.contains({{{1, 3, 2}}}));
  CHECK(fit.maximizers.contains({{{2, 3, 1}}}));
  CHECK_FALSE(fit.maximizers.contains({{{2, 3, 2}}}));
}

TEST_CASE("hyper: saturation bypasses the population and observation guards") {
  const std::vector<double> x{100000, 100001};
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(fit.N == 200002);
  CHECK(fit.m == 100001);
  CHECK(fit.k == 200001);
  CHECK(fit.maximizers.contains({{{200001, 200002, 100001}}}));
  const std::vector<double> repeated(100000, 1.0);
  auto binary = repeated;
  binary.push_back(0);
  const auto ray = cppunivariate::hyper_mle(as_span(binary), kNaN, kNaN, kNaN);
  CHECK(cppunivariate::outcome(ray).certified);
  CHECK(ray.N == 100001);
  CHECK(ray.maximizers.contains({{{200000, 200002, 1}}}));
}

TEST_CASE("hyper: a saturated binomial face can strictly beat all finite urns") {
  const std::vector<double> x{0, 1, 1, 2};
  for (const double held : {2., kNaN}) {
    const auto fit = cppunivariate::hyper_mle(as_span(x), held, kNaN, kNaN);
    CHECK(cppunivariate::outcome(fit).kind == cppunivariate::OutcomeKind::Limit);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(fit.stop_detail.limit_model == cppunivariate::StopModel::Binom);
    REQUIRE(fit.stop_detail.limit_coef.size() == 2);
    CHECK(fit.stop_detail.limit_coef[0] == 2);
    CHECK(fit.stop_detail.limit_coef[1] == .5);
  }
}

TEST_CASE("hyper: an adjacent ratio inside the old tie tolerance is strictly negative") {
  const std::vector<double> x{0, 2, 2, 2};
  const double middle = 1000000000000.;
  const double population = 2 * middle - 1;
  // The upper-minus-lower cross-product is
  // (middle-3)*(middle-1)^3 - middle*(middle-2)^3 = 3-2*middle.
  const auto approximate = cppunivariate::hyper_mle_search(as_span(x), 3, population, kNaN);
  CHECK(approximate.status == cppunivariate::HyperStatus::Tie);
  const auto fit = cppunivariate::hyper_mle(as_span(x), 3, population, kNaN);
  CHECK(fit.status == cppunivariate::HyperStatus::Ok);
  CHECK(fit.m == middle - 1);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(cppunivariate::outcome(fit).unique);
}

TEST_CASE("hyper: non-saturated all-free fit excludes larger designs and populations") {
  const std::vector<double> x{1, 1, 1, 2, 2};
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
  REQUIRE(cppunivariate::outcome(fit).kind == cppunivariate::OutcomeKind::Estimate);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(cppunivariate::outcome(fit).unique);
  CHECK(fit.N == 3);
  CHECK(fit.m == 2);
  CHECK(fit.k == 2);
  CHECK(fit.logLik == doctest::Approx(std::log(8. / 243)));
}

TEST_CASE("hyper: a strict held-design winner inside the former face margin") {
  std::vector<double> x(10259, 0);
  x.insert(x.end(), 20598, 1);
  x.insert(x.end(), 10259, 2);
  const auto approximate = cppunivariate::hyper_mle_search(as_span(x), 2, kNaN, kNaN);
  CHECK(approximate.status == cppunivariate::HyperStatus::FaceTie);
  const auto fit = cppunivariate::hyper_mle(as_span(x), 2, kNaN, kNaN);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(cppunivariate::outcome(fit).unique);
  CHECK(fit.N == 514);
  CHECK(fit.m == 257);
  CHECK(fit.logLik > approximate.stop_detail.limit_loglik);
}

TEST_CASE("hyper: exhausting the certificate keeps strict Poisson refutations") {
  const auto check = [](const std::vector<double>& x, const std::vector<double>& urn, double rate) {
    const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
    const auto outcome = cppunivariate::outcome(fit);
    CHECK(fit.status == cppunivariate::HyperStatus::Refuted);
    CHECK(outcome.kind == cppunivariate::OutcomeKind::Budget);
    CHECK_FALSE(outcome.certified);
    CHECK(fit.stop_detail.budget_exhausted);
    CHECK(fit.stop_detail.limit_model == cppunivariate::StopModel::Pois);
    CHECK(fit.stop_detail.limit_coef == std::vector<double>{rate});
    CHECK(fit.stop_detail.loglik_upper == INFINITY);
    REQUIRE(fit.stop_detail.candidates.size() == 2);
    const auto& rejected = fit.stop_detail.candidates.back();
    CHECK(rejected.coef == urn);
    CHECK(rejected.loglik_upper < fit.stop_detail.limit_loglik);
  };
  check({0, 16}, {31, 174, 47}, 8);
  check({0, 0, 0, 0, 1, 2, 2}, {10, 139, 10}, 5. / 7);
}

TEST_CASE("hyper: incompatible representable population ranges fail before search") {
  const double cap = cppunivariate::hyper_detail::kMaxCount;
  const auto check = [](const std::vector<double>& x, double k, double m) {
    for (const auto& fit : {cppunivariate::hyper_mle(as_span(x), k, kNaN, m),
                            cppunivariate::hyper_mle_search(as_span(x), k, kNaN, m)}) {
      CHECK(fit.status == cppunivariate::HyperStatus::TooLarge);
      CHECK(fit.iterations == 0);
      CHECK_FALSE(fit.stop_detail.budget_exhausted);
      CHECK(fit.stop_detail.candidates.empty());
    }
  };
  const double half = 4503599627370496.;
  check({1}, half, half + 1);
  check({0, 1}, cap, kNaN);
  check({0, 1}, kNaN, cap);
  check({0, cap}, kNaN, kNaN);
}

TEST_CASE("hyper: short complementary draws give ordinary heights near the count cap") {
  const double cap = cppunivariate::hyper_detail::kMaxCount;
  const auto check = [](const std::vector<double>& x, double N, double m, double k, double ll) {
    const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, N, kNaN);
    CHECK(cppunivariate::outcome(fit).certified);
    const auto exploratory = cppunivariate::hyper_mle_search(as_span(x), kNaN, N, kNaN);
    for (const auto& result : {fit, exploratory}) {
      CHECK(result.status == cppunivariate::HyperStatus::Ok);
      CHECK(result.N == N);
      CHECK(result.m == m);
      CHECK(result.k == k);
      CHECK(result.logLik == doctest::Approx(ll).epsilon(1e-14));
      CHECK(result.logLik < 0);
    }
    return fit;
  };
  const auto tie = check({cap - 3, cap - 2}, cap, cap - 2, cap - 1,
      std::log(2 / cap) + std::log1p(-2 / cap));
  CHECK(tie.maximizers.contains({{{cap - 1, cap, cap - 2}}}));
  const double N = cap - 1;
  check({N - 2, N - 1}, N, N - 1, N - 1, -std::log(N) + std::log1p(-1 / N));
  double log_p4 = 0;
  for (int i = 0; i < 4; ++i) log_p4 += std::log1p(-4 / (N - i));
  check({N - 8, N - 8, N - 7}, N, N - 4, N - 4,
      3 * log_p4 + std::log(16 / (N - 7)));
}

TEST_CASE("hyper: unresolved held-design comparisons still return a flagged fit") {
  const std::vector<double> x{0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 3};
  for (const bool hold_k : {true, false}) {
    const auto fit = cppunivariate::hyper_mle(as_span(x), hold_k ? 3 : kNaN, kNaN,
                                              hold_k ? kNaN : 3);
    CHECK(fit.status == cppunivariate::HyperStatus::Ok);
    CHECK_FALSE(cppunivariate::outcome(fit).certified);
    CHECK((hold_k ? fit.k : fit.m) == 3);
    CHECK(std::isfinite(fit.logLik));
    CHECK(fit.stop_detail.limit_model == cppunivariate::StopModel::Binom);
  }
}

TEST_CASE("hyper: equidispersion preflights its last Poisson slice") {
  const std::vector<double> x{0, 2};
  const auto c = cppunivariate::hyper_detail::tabulate(as_span(x));
  const cppunivariate::hyper_cert::Sample sample(c.value, c.count, c.h);
  const auto corner = cppunivariate::hyper_cert::growing_corner(sample);
  REQUIRE(corner.equidispersed);
  CHECK(corner.size == 289);
  cppunivariate::hyper_cert::Scan scan(sample);
  CHECK_FALSE(cppunivariate::hyper_cert::equidispersion_preflight(scan, corner.size, scan.poisson()));
  CHECK(scan.work == 2);
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
  CHECK(fit.status == cppunivariate::HyperStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(fit).certified);
  CHECK_FALSE(fit.stop_detail.budget_exhausted);
  CHECK(fit.stop_detail.limit_model == cppunivariate::StopModel::Pois);
}

TEST_CASE("hyper: a held-design point mass has structurally certified likelihood one") {
  const std::vector<double> x{0, 0};
  for (const auto& fit : {cppunivariate::hyper_mle(as_span(x), 3, 10, kNaN),
                          cppunivariate::hyper_mle(as_span(x), kNaN, 10, 3)}) {
    CHECK(fit.status == cppunivariate::HyperStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(cppunivariate::outcome(fit).unique);
    CHECK(fit.logLik == 0);
  }
}

TEST_CASE("hyper: large-count exploration never returns an urn below its limit") {
  const std::vector<double> x{0, 100001};
  const auto fit = cppunivariate::hyper_mle(as_span(x), kNaN, kNaN, kNaN);
  CHECK(cppunivariate::outcome(fit).kind == cppunivariate::OutcomeKind::Budget);
  CHECK(fit.stop_detail.budget_exhausted);
  CHECK(fit.stop_detail.limit_model == cppunivariate::StopModel::Pois);
  bool urn = false;
  for (const auto& c : fit.stop_detail.candidates)
    if (c.model == cppunivariate::StopModel::None) {
      urn = true;
      CHECK(c.loglik_lower < fit.stop_detail.limit_loglik);
    }
  CHECK(urn);
}

// References: dev/validation/silent-failures/counts-a.py, at two precisions.
TEST_CASE("hyper: deep and wide tails at bounded cost") {
  struct Row {double x,m,N,k,mass,lower,upper;};
  const std::vector<Row> rows{
      {1500,5000,10000,5000,-826.79234641827026692,-826.58963015648625589,0},
      {3000,9000,20000,6000,-47.571699236091146994,-6.4767726872342069146e-21,-46.48606460866842056},
      {2001000,1e7,2e7,4e6,-8.3401219905010666408,-0.14116836998873831003,-2.0275559559149453216},
      {1499999950000000,4e15,8e15,3e15,-20.47615054647792352,-4.5601329305067815427,-0.010515765673461519633}};
  for (const auto& t : rows) {
    CAPTURE(t.x);
    CHECK(std::abs(dist::dhyper(t.x,t.m,t.N,t.k,true)-t.mass)<=1e-12*std::abs(t.mass));
    CHECK(std::abs(dist::phyper(t.x,t.m,t.N,t.k,true,true)-t.lower)<=1e-12*std::max(1.,std::abs(t.lower)));
    CHECK(std::abs(dist::phyper(t.x,t.m,t.N,t.k,false,true)-t.upper)<=1e-12*std::max(1.,std::abs(t.upper)));
  }
  CHECK(dist::qhyper(-2000,5000,10000,5000,true,true)==976);
  CHECK(dist::qhyper(.5,1e7,2e7,4e6,true,false)==2000000);
  CHECK(dist::qhyper(rows[3].lower,4e15,8e15,3e15,true,true)==rows[3].x);
  // Symmetric laws have an exact tie at one half.
  CHECK(dist::qhyper(.5,1e9,2e9,1e8+1,true,false)==5e7);
  CHECK(dist::phyper(5e7,1e9,2e9,1e8+1,false,false)==.5);
}
