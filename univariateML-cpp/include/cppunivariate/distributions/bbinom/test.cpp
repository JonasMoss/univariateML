// bbinom: golden, score gate, faces, size = 1, fixed shapes, d/p/q/r.

#include "test_support.hpp"

#include "cppunivariate/distributions/bbinom/dpqr.hpp"
#include "cppunivariate/distributions/bbinom/mle.hpp"
#include "cppunivariate/distributions/binom/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"

#include <cmath>
#include <limits>
#include <vector>

namespace {

constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();

double bb_loglik(const std::vector<int> &x, double size, double a, double b) {
  double ll = 0;
  for (int v : x) ll += cppunivariate::distributions::dbbinom(v, size, a, b, true);
  return ll;
}

// ||finite-difference score|| in the free natural parameters.
double score_norm(const std::vector<int> &x, double size, double a, double b, bool free_a,
                  bool free_b) {
  double norm2 = 0;
  const double h = 1e-6;
  if (free_a) {
    const double g = (bb_loglik(x, size, a * (1 + h), b) - bb_loglik(x, size, a * (1 - h), b)) /
                     (2 * h * a);
    norm2 += g * g;
  }
  if (free_b) {
    const double g = (bb_loglik(x, size, a, b * (1 + h)) - bb_loglik(x, size, a, b * (1 - h))) /
                     (2 * h * b);
    norm2 += g * g;
  }
  return std::sqrt(norm2);
}

std::vector<int> sample(unsigned seed, int n, double size, double a, double b) {
  cppunivariate::distributions::StdRng<> rng(seed);
  std::vector<int> x;
  for (int i = 0; i < n; ++i)
    x.push_back(static_cast<int>(cppunivariate::distributions::rbbinom(rng, size, a, b)));
  return x;
}

cppunivariate::BbinomResult fit(const std::vector<int> &x, double size, double a = kNaN,
                                double b = kNaN) {
  return cppunivariate::bbinom_mle({x.data(), x.size()}, size, 1e-10, 100, a, b);
}

}  // namespace

TEST_CASE("bbinom: golden and score gate") {
  const auto g = mltest::load_distribution_golden("bbinom");
  std::vector<int> x;
  for (double v : g.data) x.push_back(static_cast<int>(v));
  const double size = g.estimates.at("size");
  const auto r = fit(x, size);
  REQUIRE(r.status == cppunivariate::BbinomStatus::Ok);
  CHECK(r.alpha == doctest::Approx(g.estimates.at("alpha")).epsilon(mltest::kGolden_bbinom).scale(0));
  CHECK(r.beta == doctest::Approx(g.estimates.at("beta")).epsilon(mltest::kGolden_bbinom).scale(0));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_bbinom).scale(0));
  CHECK(r.logLik == doctest::Approx(bb_loglik(x, size, r.alpha, r.beta)).epsilon(1e-12));
  CHECK(score_norm(x, size, r.alpha, r.beta, true, true) < 1e-3);
}

TEST_CASE("bbinom: interior fits pass the score gate, including mean above size / 2") {
  const double shapes[][3] = {{10, 2, 3}, {20, 5, 1.2}, {5, 0.3, 0.4}, {40, 30, 60}, {3, 1, 1}};
  unsigned seed = 11;
  for (const auto &s : shapes) {
    const auto x = sample(seed++, 2000, s[0], s[1], s[2]);
    const auto r = fit(x, s[0]);
    REQUIRE(r.status == cppunivariate::BbinomStatus::Ok);
    CHECK(score_norm(x, s[0], r.alpha, r.beta, true, true) < 1e-3);
    CHECK(r.logLik == doctest::Approx(bb_loglik(x, s[0], r.alpha, r.beta)).epsilon(1e-11));
    // Mirroring the data swaps the shapes.
    std::vector<int> y;
    for (int v : x) y.push_back(static_cast<int>(s[0]) - v);
    const auto m = fit(y, s[0]);
    REQUIRE(m.status == cppunivariate::BbinomStatus::Ok);
    CHECK(m.alpha == doctest::Approx(r.beta).epsilon(1e-7));
    CHECK(m.beta == doctest::Approx(r.alpha).epsilon(1e-7));
  }
}

TEST_CASE("bbinom: binomial face, compared by maximised likelihood") {
  // Binomial data: not overdispersed; the binomial face wins (or ties).
  cppunivariate::distributions::StdRng<> rng(5);
  std::vector<int> x;
  for (int i = 0; i < 3000; ++i)
    x.push_back(static_cast<int>(cppunivariate::distributions::rbinom(rng, 12, 0.35)));
  double mean = 0;
  for (int v : x) mean += v;
  mean /= x.size();
  const auto r = fit(x, 12);
  double binom_ll = 0;
  for (int v : x) binom_ll += cppunivariate::distributions::dbinom(v, 12, mean / 12, true);
  // A binomial sample is overdispersed half the time; when it is, the
  // interior beta-binomial fit is returned and beats the binomial face.
  if (r.status == cppunivariate::BbinomStatus::Ok) {
    CHECK(r.logLik > binom_ll + 1e-8 * x.size());
  } else {
    CHECK(r.status == cppunivariate::BbinomStatus::BinomialLimit);
    CHECK(r.logLik == doctest::Approx(binom_ll).epsilon(1e-12));
  }
  // Underdispersed: var < N p (1 - p).
  const std::vector<int> under{4, 5, 5, 6, 5, 4, 6, 5, 5, 5};
  const auto u = fit(under, 10);
  CHECK(u.status == cppunivariate::BbinomStatus::BinomialLimit);
}

TEST_CASE("bbinom: endpoint-only, point-mass, size 0 and size 1 samples") {
  const std::vector<int> ends{0, 0, 7, 7, 7, 0};
  const auto e = fit(ends, 7);
  CHECK(e.status == cppunivariate::BbinomStatus::TwoPointLimit);
  CHECK(e.logLik == doctest::Approx(6 * std::log(0.5)));
  // An interior observation makes the two-point face unreachable.
  const std::vector<int> ends1{0, 0, 7, 7, 7, 0, 3};
  CHECK(fit(ends1, 7).status == cppunivariate::BbinomStatus::Ok);
  CHECK(fit({0, 0, 0}, 4).status == cppunivariate::BbinomStatus::PointMass);
  CHECK(fit({4, 4}, 4).status == cppunivariate::BbinomStatus::PointMass);
  CHECK(fit({0, 0}, 0).status == cppunivariate::BbinomStatus::Unidentified);
  // size = 1: Bernoulli, alpha + beta unidentified unless a shape is fixed.
  const std::vector<int> bern{0, 1, 1, 0, 1};
  CHECK(fit(bern, 1).status == cppunivariate::BbinomStatus::Unidentified);
  const auto held = fit(bern, 1, 2.0);
  REQUIRE(held.status == cppunivariate::BbinomStatus::Ok);
  CHECK(held.beta == doctest::Approx(2.0 * 2 / 3).epsilon(1e-9));
  // Holding a shape removes the endpoint escape.
  const auto ends_held = fit(ends, 7, 0.5);
  REQUIRE(ends_held.status == cppunivariate::BbinomStatus::Ok);
  CHECK(score_norm(ends, 7, 0.5, ends_held.beta, false, true) < 1e-6);
  CHECK(fit({0, 0, 0}, 4, 1.0).status == cppunivariate::BbinomStatus::PointMass);
}

TEST_CASE("bbinom: input validation") {
  const std::vector<int> x{1, 2, 3};
  CHECK(fit(x, 2).status == cppunivariate::BbinomStatus::SizeTooSmall);
  CHECK(fit(x, 3.5).status == cppunivariate::BbinomStatus::InvalidInput);
  CHECK(fit(x, -1).status == cppunivariate::BbinomStatus::InvalidInput);
  CHECK(fit(x, kNaN).status == cppunivariate::BbinomStatus::Unsupported);
  CHECK(fit(x, 5, 1.0, 1.0).status == cppunivariate::BbinomStatus::Ok);
  CHECK(fit(x, 5, -1.0).status == cppunivariate::BbinomStatus::InvalidInput);
  CHECK(fit({-1, 2}, 5).status == cppunivariate::BbinomStatus::InvalidInput);
  CHECK(fit({}, 5).status == cppunivariate::BbinomStatus::InvalidInput);
}

TEST_CASE("bbinom: fixed alpha or beta") {
  const auto x = sample(3, 1500, 15, 2.5, 4);
  const auto a = fit(x, 15, 2.5);
  REQUIRE(a.status == cppunivariate::BbinomStatus::Ok);
  CHECK(a.alpha == 2.5);
  CHECK(score_norm(x, 15, 2.5, a.beta, false, true) < 1e-3);
  const auto b = fit(x, 15, kNaN, 4.0);
  REQUIRE(b.status == cppunivariate::BbinomStatus::Ok);
  CHECK(b.beta == 4.0);
  CHECK(score_norm(x, 15, b.alpha, 4.0, true, false) < 1e-3);
  const auto free = fit(x, 15);
  CHECK(free.logLik >= a.logLik);
  CHECK(free.logLik >= b.logLik);
  // A fixed shape far from the truth still has an interior maximiser.
  const auto far = fit(x, 15, 1e-3);
  REQUIRE(far.status == cppunivariate::BbinomStatus::Ok);
  CHECK(score_norm(x, 15, 1e-3, far.beta, false, true) < 1e-3);
}

TEST_CASE("bbinom: d/p/q/r") {
  namespace d = cppunivariate::distributions;
  double total = 0;
  for (int k = 0; k <= 10; ++k) total += d::dbbinom(k, 10, 2, 3, false);
  CHECK(total == doctest::Approx(1).epsilon(1e-13));
  // Independent value (80-digit log-gamma evaluation, discrete-mixtures note).
  CHECK(d::dbbinom(3, 10, 2, 5, true) == doctest::Approx(-1.80280930541464).epsilon(1e-13));
  CHECK(d::dbbinom(5, 10, 1e12, 1e12, true) ==
        doctest::Approx(-1.40204271809053).epsilon(1e-12));
  CHECK(d::dbbinom(5, 10, 1e15, 1e15, true) ==
        doctest::Approx(d::dbinom(5, 10, 0.5, true)).epsilon(1e-12));
  CHECK(d::dbbinom(0, 10, 1e-320, 1e-320, false) == doctest::Approx(0.5).epsilon(1e-11));
  CHECK(d::dbbinom(5, 10, 1e308, 1e308, true) ==
        doctest::Approx(d::dbinom(5, 10, 0.5, true)).epsilon(1e-12));
  CHECK(d::dbbinom(11, 10, 2, 3, false) == 0);
  CHECK(d::dbbinom(2.5, 10, 2, 3, false) == 0);
  CHECK(std::isnan(d::dbbinom(2, 10, -1, 3, false)));
  for (int k = -1; k <= 10; ++k) {
    double cdf = 0;
    for (int j = 0; j <= k; ++j) cdf += d::dbbinom(j, 10, 2, 3, false);
    CHECK(d::pbbinom(k, 10, 2, 3, true, false) == doctest::Approx(cdf).epsilon(1e-13));
    CHECK(d::pbbinom(k, 10, 2, 3, false, false) == doctest::Approx(1 - cdf).epsilon(1e-12));
  }
  for (double p : {0.0, 1e-9, 0.1, 0.4545454545, 0.5, 0.9, 1.0}) {
    for (bool lower : {true, false}) {
      const double q = d::qbbinom(p, 10, 2, 3, lower, false);
      if (lower) {
        CHECK(d::pbbinom(q, 10, 2, 3, true, false) >= p);
        if (q > 0) CHECK(d::pbbinom(q - 1, 10, 2, 3, true, false) < p);
      } else {
        CHECK(d::pbbinom(q, 10, 2, 3, false, false) <= p);
        if (q > 0) CHECK(d::pbbinom(q - 1, 10, 2, 3, false, false) > p);
      }
    }
  }
  CHECK(d::qbbinom(std::log(0.5), 10, 2, 3, true, true) == d::qbbinom(0.5, 10, 2, 3, true, false));
  CHECK(std::isnan(d::qbbinom(1.5, 10, 2, 3, true, false)));
  const auto x = sample(9, 20000, 10, 2, 3);
  double mean = 0;
  for (int v : x) mean += v;
  CHECK(mean / x.size() == doctest::Approx(4.0).epsilon(0.02));
}

TEST_CASE("bbinom: certificate detects a missed peak and bounds a concave numerator") {
  // A grid-only search would miss this arbitrarily narrow peak.
  const std::vector<double> grid{0, 1};
  CHECK_FALSE(cppunivariate::bbinom_detail::certify(grid, 0.0, 1e-8,
    [](double a, double, double b) { return a < 0.123456 && b > 0.123456 ? 1.0 : 0.0; }));
  CHECK(cppunivariate::bbinom_detail::certify(grid, 1.0, 1e-8,
    [](double, double, double) { return 1.0; }));
  cppunivariate::bbinom_detail::Data d;
  d.size = 3; d.n = 6; d.sum = 9;
  d.A = {4,3,2}; d.C = {4,3,2};
  for (double a : {0.0,0.01,0.2,2.0}) {
    const double b = a + 0.15, m = (a+b)/2;
    const double upper = cppunivariate::bbinom_detail::profile_bound(d,a,m,b);
    for (int i = 0; i <= 20; ++i) {
      const double s = a + (b-a)*i/20;
      const auto point = cppunivariate::bbinom_detail::profile(d,s,.5);
      CHECK(point.value <= upper);
    }
  }
}

TEST_CASE("bbinom: inward binomial score uses variance with divisor n") {
  const std::vector<int> x{0,1,1,2,4,4};
  cppunivariate::bbinom_detail::Data d;
  d.size = 4; d.n = x.size(); d.A.assign(4,0); d.C.assign(4,0);
  double sum2 = 0;
  for (int v : x) {
    d.sum += v; sum2 += v*v;
    for (int j = 0; j < 4; ++j) { d.A[j] += v>j; d.C[j] += v<4-j; }
  }
  const double mean = d.sum/d.n, p = mean/4;
  const double variance = sum2/d.n-mean*mean;
  const double expected = d.n*(variance-4*p*(1-p))/(2*p*(1-p));
  const double s = 1e-8;
  double g, H;
  cppunivariate::bbinom_detail::profile_derivs(d,s,cppunivariate::bbinom_detail::solve_p(d,s,p),g,H);
  CHECK(g/s == doctest::Approx(expected).epsilon(1e-6));
}

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("bbinom: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("bbinom",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dbbinom(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pbbinom(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qbbinom(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rbbinom(rng, p[0], p[1], p[2]); });
}

TEST_CASE("bbinom: fully held and both-shape-held integer profiles") {
 for(auto x:{std::vector<int>{0,1,2,4},std::vector<int>{0,0},std::vector<int>{3,3}}) {
  const auto f=fit(x,kNaN,2,3);
  REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
  CHECK(f.alpha==2);CHECK(f.beta==3);
  CHECK(f.logLik==doctest::Approx(bb_loglik(x,f.size,2,3)).epsilon(1e-10));
  for(int k=*std::max_element(x.begin(),x.end());k<80;++k)CHECK(f.logLik>=bb_loglik(x,k,2,3)-1e-10);
 }
}

TEST_CASE("bbinom: held shapes cross the old cap without a size scan") {
  const auto mixed=fit({0,2,3},kNaN,2,1e9);
  REQUIRE(mixed.status==cppunivariate::BbinomStatus::Ok);
  CHECK(mixed.size==833333334);
  CHECK(cppunivariate::outcome(mixed).certified);
  CHECK(cppunivariate::outcome(mixed).unique);
  const auto tied=fit({1,1},kNaN,1,100000001);
  CHECK(tied.maximizers.size==1);
  REQUIRE(tied.stop_detail.candidates.size()==2);
  CHECK(tied.stop_detail.candidates[0].coef[0]==100000000);
  CHECK(tied.stop_detail.candidates[1].coef[0]==100000001);
  const auto unresolved=fit({0,2,3},kNaN,2,4);
  CHECK_FALSE(cppunivariate::outcome(unresolved).certified);
  CHECK_FALSE(cppunivariate::outcome(unresolved).uniqueness_known);
}

TEST_CASE("bbinom: P3 unfinished optimizer is a failure") {
  auto g=mltest::load_distribution_golden("bbinom");
  const std::vector<int> values(g.data.begin(),g.data.end());
  const cppunivariate::ispan ix{values.data(),values.size()};
  CHECK(cppunivariate::bbinom_mle(ix,10,1e-8,1).status==cppunivariate::BbinomStatus::IterationFailure);
}

TEST_CASE("bbinom: unsupported free-size shape profiles never return an estimate") {
  const std::vector<int> x{0, 1, 2, 4, 8};
  for (const auto &shapes : std::vector<std::pair<double, double>>{
           {kNaN, kNaN}}) {
    const auto result = fit(x, kNaN, shapes.first, shapes.second);
    CHECK(result.status == cppunivariate::BbinomStatus::Unsupported);
  }
}


TEST_CASE("bbinom: held beta free size certificates") {
  const std::vector<int> x{0, 1, 2, 4};
  const auto result = fit(x, kNaN, kNaN, 0.5);
  REQUIRE(result.status == cppunivariate::BbinomStatus::Ok);
  CHECK(result.size == 4);
  for (int n = 4; n <= 30; ++n) {
    const auto candidate = fit(x, n, kNaN, 0.5);
    REQUIRE(candidate.status == cppunivariate::BbinomStatus::Ok);
    CHECK(result.logLik >= candidate.logLik - 1e-7);
  }
  CHECK(fit(std::vector<int>{3,3}, kNaN, kNaN, 2).status == cppunivariate::BbinomStatus::PointMass);
  CHECK(fit(std::vector<int>{0,0}, kNaN, kNaN, 2).status == cppunivariate::BbinomStatus::Unidentified);
  CHECK(fit(x, kNaN, kNaN, 1e9).status == cppunivariate::BbinomStatus::Ok);
  const auto distant=fit(x,kNaN,kNaN,1e9);
  CHECK(distant.certified);
  CHECK(distant.size==336318677);
}

TEST_CASE("bbinom: seeded held-beta searches agree with a dense size grid") {
  unsigned int seed = 113;
  for (int rep = 0; rep < 6; ++rep) {
    std::vector<int> x{0, 4};
    for (int i = 0; i < 8; ++i) {
      seed = seed * 1664525u + 1013904223u;
      x.push_back(static_cast<int>((seed >> 16) % 5));
    }
    const double b = rep % 3 == 0 ? .5 : (rep % 3 == 1 ? 1.2 : 2.75);
    const auto result = fit(x, kNaN, kNaN, b);
    REQUIRE(result.status == cppunivariate::BbinomStatus::Ok);
    for (int n = 4; n <= 40; ++n) {
      const auto candidate = fit(x, n, kNaN, b);
      REQUIRE(candidate.status == cppunivariate::BbinomStatus::Ok);
      CHECK(result.logLik >= candidate.logLik - 1e-7);
    }
  }
}

TEST_CASE("bbinom: held alpha free-size certificates and negative binomial limit") {
  const std::vector<int> x{0, 0, 1, 1};
  const auto result = fit(x, kNaN, 1, kNaN);
  REQUIRE(result.status == cppunivariate::BbinomStatus::Ok);
  CHECK(result.size == 1);
  for (int n = 1; n <= 30; ++n) {
    const auto candidate = fit(x, n, 1, kNaN);
    REQUIRE(candidate.status == cppunivariate::BbinomStatus::Ok);
    CHECK(result.logLik >= candidate.logLik - 1e-7);
  }
  CHECK(fit(std::vector<int>{0, 0}, kNaN, 1, kNaN).status == cppunivariate::BbinomStatus::Unidentified);
  CHECK(fit(std::vector<int>{3, 3}, kNaN, 1, kNaN).status == cppunivariate::BbinomStatus::PointMass);
  CHECK(fit(std::vector<int>{0, 1001}, kNaN, 1, kNaN).status == cppunivariate::BbinomStatus::Ok);
  CHECK(fit(std::vector<int>{0, 1001}, kNaN, 1, kNaN).certified);
  const auto losing = fit(std::vector<int>{0, 0, 0, 10}, kNaN, 1, kNaN);
  CHECK(cppunivariate::outcome(losing).kind == cppunivariate::OutcomeKind::Limit);
  CHECK(cppunivariate::outcome(losing).certified);
  CHECK(losing.stop_detail.limit_model == cppunivariate::StopModel::Nbinom);
}

TEST_CASE("bbinom: seeded held-alpha searches agree with finite size profiles") {
  unsigned int seed = 113;
  for (int rep = 0; rep < 3; ++rep) {
    std::vector<int> x{0, 0, 0, 0, 1, 1, 1, 1};
    for (int i = 0; i < 4; ++i) {
      seed = seed * 1664525u + 1013904223u;
      x.push_back(static_cast<int>((seed >> 16) & 1u));
    }
    const auto result = fit(x, kNaN, 1, kNaN);
    REQUIRE(result.status == cppunivariate::BbinomStatus::Ok);
    for (int n = 1; n <= 20; ++n) {
      const auto candidate = fit(x, n, 1, kNaN);
      REQUIRE(candidate.status == cppunivariate::BbinomStatus::Ok);
      CHECK(result.logLik >= candidate.logLik - 1e-7);
    }
  }
}

TEST_CASE("bbinom: zero first correction at unit alpha still gives a signed tail") {
  const std::vector<int> x{0,0,0,2};
  const auto flat=fit(x,kNaN,1,kNaN);
  REQUIRE(flat.status==cppunivariate::BbinomStatus::NbinomLimit);
  CHECK(flat.stop_detail.limit_loglik==doctest::Approx(std::log(16./729)));
  CHECK_FALSE(flat.stop_detail.budget_exhausted);
  const auto finite=fit(x,kNaN,.99,kNaN);
  REQUIRE(finite.status==cppunivariate::BbinomStatus::Ok);
  CHECK(finite.certified);
  CHECK(finite.size==32);
  CHECK(finite.logLik>finite.stop_detail.limit_loglik);
  CHECK(fit(x,kNaN,70,kNaN).status==cppunivariate::BbinomStatus::NbinomLimit);
}

TEST_CASE("bbinom: structured stop payloads") {
  const std::vector<int> x{0,1,1,2};
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},2,1e-10,100);
  REQUIRE(r.status==cppunivariate::BbinomStatus::BinomialLimit);
  REQUIRE(r.stop_detail.limit_coef.size()==2);
  CHECK(r.stop_detail.limit_coef[0]==2);
  CHECK(r.stop_detail.limit_coef[1]==.5);
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(2*std::log(.25)+2*std::log(.5)));
  const std::vector<int> endpoints{0,0,5};
  const auto f=cppunivariate::bbinom_mle({endpoints.data(),endpoints.size()},5,1e-10,100);
  REQUIRE(f.stop_detail.limit_coef.size()==3);
  CHECK(f.stop_detail.limit_coef[1]==5);
  CHECK(f.stop_detail.limit_coef[2]==doctest::Approx(1./3));
  const std::vector<int> spread{0,0,0,10};
  const auto b=cppunivariate::bbinom_mle({spread.data(),spread.size()},NAN,1e-10,100,1,NAN);
  CHECK(b.status==cppunivariate::BbinomStatus::NbinomLimit);
  CHECK_FALSE(b.stop_detail.budget_exhausted);
  REQUIRE(b.stop_detail.candidates.size()>=2);
  for(const auto& c:b.stop_detail.candidates)
    if(c.model==cppunivariate::StopModel::None)CHECK(c.loglik_lower<b.stop_detail.limit_loglik);
  CHECK(b.stop_detail.limit_model==cppunivariate::StopModel::Nbinom);
  CHECK(b.stop_detail.loglik_upper==b.stop_detail.limit_loglik);
  CHECK(b.stop_detail.loglik_lower==b.stop_detail.limit_loglik);
  REQUIRE(b.stop_detail.limit_coef.size()==2);
  CHECK(b.stop_detail.limit_coef[0]==1);
  CHECK(b.stop_detail.limit_coef[1]==doctest::Approx(1./3.5));
  const auto budget=cppunivariate::bbinom_mle({spread.data(),spread.size()},NAN,1e-10,100,.1,NAN);
  if(budget.status==cppunivariate::BbinomStatus::SizeBudget)CHECK(budget.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("bbinom: signed binomial face including zero score") {
  for(const auto& x:std::vector<std::vector<int>>{{0,1,1,2},{4,5,5,6,5,4,6,5,5,5},{1,1,1}}) {
    const int N=x.size()==4?2:10;
    const auto r=fit(x,N);
    CHECK(r.status==cppunivariate::BbinomStatus::BinomialLimit);
    CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::Binom);
  }
}

TEST_CASE("bbinom: finite gain below the former face preference is retained") {
  std::vector<int>x(100002,1);
  for(int i=0;i<25001;++i){x[i]=0;x[x.size()-1-i]=2;}
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},2);
  REQUIRE(r.status==cppunivariate::BbinomStatus::Ok);
  // Symmetry and the saturated N=2 frequencies give rho=1/50001.
  CHECK(r.alpha==doctest::Approx(25000).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.beta==doctest::Approx(25000).epsilon(mltest::kFitReferenceTol).scale(0));
}

TEST_CASE("bbinom: signed face neighbourhood has no positive-score shortcut") {
  cppunivariate::bbinom_detail::Data d;
  d.size=2;d.n=4;d.sum=4;d.total=4;d.A={3,1};d.C={3,1};
  CHECK(cppunivariate::bbinom_detail::face_neighbourhood(d,6)>0);
  d.A={2,2};d.C={2,2};
  CHECK(cppunivariate::bbinom_detail::face_neighbourhood(d,8)==0);
  d.A={4,0};d.C={4,0};
  CHECK(cppunivariate::bbinom_detail::face_neighbourhood(d,4)>0);
}

TEST_CASE("bbinom: general profile preserves a small positive finite gain") {
  std::vector<int>x;
  for(int v=0;v<4;++v)
    x.insert(x.end(),(v==0 || v==3)?12501:37499,v);
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},3);
  REQUIRE(r.status==cppunivariate::BbinomStatus::Ok);
  // This symmetric four-cell table is exactly on the beta-binomial surface.
  CHECK(r.alpha==doctest::Approx(18749.5).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.beta==doctest::Approx(18749.5).epsilon(mltest::kFitReferenceTol).scale(0));
}

TEST_CASE("bbinom: curvature closes a near-zero negative face score") {
  std::vector<int>x;
  const int frequencies[]{1000,3001,2999,1000};
  for(int v=0;v<4;++v)x.insert(x.end(),frequencies[v],v);
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},3,1e-10,100);
  // The exact face-score numerator is -2. Curvature enlarges the tiny
  // first-order strip enough to close the strict comparison.
  REQUIRE(r.status==cppunivariate::BbinomStatus::BinomialLimit);
  for(int& value:x)value=3-value;
  const auto reflected=cppunivariate::bbinom_mle({x.data(),x.size()},3,1e-10,100);
  REQUIRE(reflected.status==cppunivariate::BbinomStatus::BinomialLimit);
  CHECK(reflected.logLik==doctest::Approx(r.logLik).epsilon(1e-12));
  CHECK(reflected.stop_detail.limit_coef[1]==doctest::Approx(1-r.stop_detail.limit_coef[1]).epsilon(1e-14));
  REQUIRE(!r.stop_detail.candidates.empty());
  for(const auto& c:r.stop_detail.candidates) {
    for(double coefficient:c.coef)CHECK(std::isfinite(coefficient));
    CHECK(std::isfinite(c.loglik_lower));
  }
}

TEST_CASE("bbinom: final-cell exhaustion retains finite and face witnesses") {
  const std::vector<int>x{0,1,1,2,2,3,4,5,7,10};
  cppunivariate::bbinom_detail::CellWork reference(1000000000);
  const auto fitted=cppunivariate::bbinom_mle_work({x.data(),x.size()},10,1e-10,100,kNaN,kNaN,reference);
  REQUIRE(fitted.status==cppunivariate::BbinomStatus::Ok);
  cppunivariate::bbinom_detail::CellWork limited(reference.used-1);
  const auto stopped=cppunivariate::bbinom_mle_work({x.data(),x.size()},10,1e-10,100,kNaN,kNaN,limited);
  CHECK(stopped.status==cppunivariate::BbinomStatus::Ok);
  CHECK_FALSE(stopped.certified);
  CHECK(stopped.stop_detail.budget_exhausted);
  CHECK(stopped.stop_detail.limit_model==cppunivariate::StopModel::Binom);
  CHECK(stopped.stop_detail.candidates.size()>=2);
}

#include "cppunivariate/distributions/bbinom/dpqr.hpp"
TEST_CASE("bbinom: quantile search guards and representability") {
  CHECK(cppunivariate::distributions::qbbinom(.5,10,1e308,1e308,true,false)==5);
  CHECK(cppunivariate::distributions::qbbinom(.5,100,2,2,true,false)==50);
}

TEST_CASE("bbinom: coefficient enclosures contain a saturated size-three maximizer") {
  cppunivariate::bbinom_detail::Data d;
  d.size=3;d.n=6;d.sum=9;d.total=9;d.squares=19;
  d.A={5,3,1};d.C={5,3,1}; // frequencies (1,2,2,1): alpha=beta=4
  cppunivariate::bbinom_detail::Enclosure box;
  REQUIRE(cppunivariate::bbinom_detail::profile_enclosure(d,.126,1e-10,box));
  CHECK(box.alpha_lo<=4);CHECK(box.alpha_hi>=4);
  CHECK(box.beta_lo<=4);CHECK(box.beta_hi>=4);
  CHECK(box.alpha_hi-box.alpha_lo<=4e-10);
  CHECK(box.beta_hi-box.beta_lo<=4e-10);
  CHECK(box.p/box.s==doctest::Approx(4).epsilon(1e-10));
  bool exhausted=false;
  // The region around the certified root cannot conceal a better outside mode.
  CHECK_FALSE(cppunivariate::bbinom_detail::exclude_outside(
    std::vector<double>{0,1},box,0,
    [](double,double,double){return 1.;},2,exhausted));
}

TEST_CASE("bbinom: rational saturated tables certify every fixed-size free subset") {
  // Integer beta-binomial shapes give rational probabilities. Frequencies
  // below are exact, not simulated: they attain the multinomial upper bound.
  const std::vector<std::vector<int>> tables{{10,12,9,4},{1,1,1,1,1,1,1}};
  const std::vector<double> aa{2,1},bb{3,1};
  for(std::size_t k=0;k<tables.size();++k) {
    std::vector<int>x;
    for(std::size_t j=0;j<tables[k].size();++j)x.insert(x.end(),tables[k][j],static_cast<int>(j));
    const int size=static_cast<int>(tables[k].size())-1;
    for(int mask=0;mask<3;++mask) {
      auto result=fit(x,size,mask==1?aa[k]:kNaN,mask==2?bb[k]:kNaN);
      REQUIRE(result.status==cppunivariate::BbinomStatus::Ok);
      CHECK(result.alpha==doctest::Approx(aa[k]).epsilon(1e-10));
      CHECK(result.beta==doctest::Approx(bb[k]).epsilon(1e-10));
    }
  }
}

TEST_CASE("bbinom: impossible coefficient precision stops with a finite witness") {
  const std::vector<int>x{0,1,1,2,2,3,4,5,7,10};
  for(int mask=0;mask<3;++mask) {
    const auto result=cppunivariate::bbinom_mle({x.data(),x.size()},10,1e-18,500,
      mask==1?2:kNaN,mask==2?3:kNaN);
    CHECK(result.status==cppunivariate::BbinomStatus::IterationFailure);
    CHECK(result.accuracy_failure);
  CHECK_FALSE(result.certified);
    CHECK(result.stop_detail.loglik_upper==INFINITY);
    REQUIRE(!result.stop_detail.candidates.empty());
    CHECK(std::isfinite(result.stop_detail.candidates.back().loglik_lower));
  }
}

TEST_CASE("bbinom: one held shape has an identified Bernoulli maximum") {
  const std::vector<int>x{0,0,1,1,1};
  const auto a=fit(x,1,2,kNaN),b=fit(x,1,kNaN,3);
  REQUIRE(a.status==cppunivariate::BbinomStatus::Ok);
  REQUIRE(b.status==cppunivariate::BbinomStatus::Ok);
  CHECK(a.beta==doctest::Approx(4./3).epsilon(1e-10));
  CHECK(b.alpha==doctest::Approx(4.5).epsilon(1e-10));
}


TEST_CASE("bbinom: non-finite held-shape search bounds stop before grid allocation") {
  const std::vector<int>x{0,1,2,4};
  for(double held:{1e-320,1e308}) {
    const auto a=fit(x,10,held,kNaN),b=fit(x,10,kNaN,held);
    CHECK(a.status==cppunivariate::BbinomStatus::IterationFailure);
    CHECK(b.status==cppunivariate::BbinomStatus::IterationFailure);
    CHECK(a.stop_detail.loglik_upper==INFINITY);
    CHECK(b.stop_detail.loglik_upper==INFINITY);
  }
}

TEST_CASE("bbinom: the held-alpha size winner agrees with its conditional fit") {
  const std::vector<int> x{107,93,134,116,57,77,236,117};
  const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,100,5,NAN);
  REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
  CHECK(f.certified);CHECK(f.alpha==5);CHECK(std::isfinite(f.beta));
  const auto held=cppunivariate::bbinom_mle({x.data(),x.size()},f.size,1e-10,100,5,NAN);
  CHECK(f.logLik==doctest::Approx(held.logLik).epsilon(1e-10));
}

TEST_CASE("bbinom: a size certificate dominates every prefix size and its limit") {
  for(double a:{.4,1.,1.6})for(const auto& x:std::vector<std::vector<int>>{{0,0,0,10},{0,3,10,48},{1,2,9}}) {
    const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,100,a,NAN);
    const bool finite=f.status==cppunivariate::BbinomStatus::Ok;
    REQUIRE((finite || f.status==cppunivariate::BbinomStatus::NbinomLimit));
    CHECK(cppunivariate::outcome(f).certified);
    const double height=finite?f.logLik:f.stop_detail.limit_loglik;
    if(std::isfinite(f.stop_detail.limit_loglik))CHECK(height>=f.stop_detail.limit_loglik-1e-9);
    const int top=*std::max_element(x.begin(),x.end());
    for(int N=top;N<=top+40;++N) {
      const auto fixed=cppunivariate::bbinom_mle({x.data(),x.size()},N,1e-10,100,a,NAN);
      REQUIRE(fixed.status==cppunivariate::BbinomStatus::Ok);
      CHECK(height>=fixed.logLik-1e-8);
    }
  }
}


TEST_CASE("bbinom: distant size winners enclose their conditional coefficients") {
  {
    const std::vector<int> x{2,4,0,1,4,0,1,2,1,4,3,3,0,1,0,0};
    const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,500,NAN,1000000000.0);
    REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
    CHECK(f.certified);
    CHECK(f.size==564234131);
    CHECK(cppunivariate::outcome(f).unique);
    CHECK_FALSE(f.stop_detail.budget_exhausted);
    CHECK(std::abs(f.alpha-2.880010114647486)<=1e-10*2.880010114647486);
    CHECK(f.beta==1000000000.0);
    const auto short_run=cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,1,NAN,1e9);
    CHECK(cppunivariate::outcome(short_run).kind==cppunivariate::OutcomeKind::Budget);
    CHECK(short_run.stop_detail.loglik_upper==INFINITY);
    CHECK(short_run.stop_detail.limit_model==cppunivariate::StopModel::None);
  }
  {
    const std::vector<int> x{107,93,134,116,57,77,236,117};
    const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,500,5,NAN);
    REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
    CHECK(f.certified);
    CHECK(f.size==1556.0);
    CHECK(f.alpha==5);
    CHECK(std::abs(f.beta-(61.431040401128783))<=1e-10*61.431040401128783);
  }
}

TEST_CASE("bbinom: symmetric near-binomial fallback keeps exact public shapes") {
  std::vector<int> x;
  for(int v=0;v<4;++v)x.insert(x.end(),v==0||v==3?1251:3749,v);
  for(double tol:{1e-10,1e-18}) {
    const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},3,tol,tol==1e-10?50:500);
    REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
    // With 50 iterations, rounding decides whether the enclosure closes before
    // the fallback takes over. Both are valid; only the fallback is exact.
    // At 1e-18 the enclosure's rounding allowance rules out certification.
    if(tol==1e-18)CHECK_FALSE(f.certified);
    const double allowance=f.certified?tol*1874.5:0;
    CHECK(std::abs(f.alpha-1874.5)<=allowance);CHECK(std::abs(f.beta-1874.5)<=allowance);
  }
  std::vector<int> y(126,0);y.insert(y.end(),248,1);y.insert(y.end(),126,2);
  const auto f=cppunivariate::bbinom_mle({y.data(),y.size()},2,1e-18);
  REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
  CHECK(f.alpha==62);CHECK(f.beta==62);
}

TEST_CASE("bbinom: represented asymmetric stationary shapes survive sub-machine tolerance") {
  std::vector<int>x(10,0);x.insert(x.end(),12,1);x.insert(x.end(),9,2);x.insert(x.end(),4,3);
  const auto f=cppunivariate::bbinom_mle({x.data(),x.size()},3,1e-18);
  REQUIRE(f.status==cppunivariate::BbinomStatus::Ok);
  CHECK(f.alpha==2);CHECK(f.beta==3);
}

TEST_CASE("bbinom: exact-input extreme arithmetic regression") {
  CHECK(cppunivariate::distributions::pbbinom(0.0,10.0,1.0,1e-08,false,true) == doctest::Approx(-9.999999995e-10).epsilon(1e-10));
}

TEST_CASE("bbinom: small held shapes large-count logLik avoids accumulated cancellation") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},1000019.,1e-10,100,
      1.9337387365835597,2.9406650178896676);
  REQUIRE(r.status==cppunivariate::BbinomStatus::Ok);
  // Independent 100/150-digit log-gamma identity, exact binary64 shapes.
  CHECK(r.logLik==doctest::Approx(-164.81779817797852).epsilon(1e-12));
}

TEST_CASE("bbinom: gamma-ratio likelihood retains tiny-shape endpoint terms") {
  const std::vector<int> x{0,1000,2000};
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},2000.,1e-10,100,1e-300,1.);
  REQUIRE(r.status==cppunivariate::BbinomStatus::Ok);
  // For beta=1 and alpha -> 0, f(k)=alpha/k + O(alpha^2), k>0,
  // and log f(0)=O(alpha log N); omitted terms here are below 1e-296.
  CHECK(r.logLik==doctest::Approx(2*std::log(1e-300)-std::log(1000.)-std::log(2000.)).epsilon(1e-12));
}

TEST_CASE("bbinom: archived density seam 75") {
  const std::vector<double> data{1000000.0,1000001.0,1000003.0,1000008.0,1000011.0};
  const std::vector<double> expected{-32.39044527010248,-32.487698320393214,-32.698183664856316,-33.353183800415,-33.888287122211494};
  for(std::size_t i=0;i<data.size();++i) {
    const double actual=cppunivariate::distributions::dbbinom(data[i],1000019.0,1.9337387365835597,2.9406650178896676,true);
    CHECK(std::abs(actual-expected[i])<=1e-10*std::max(1.0,std::abs(expected[i])));
  }
}

TEST_CASE("bbinom: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("bbinom",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pbbinom(x,t[0], t[1], t[2],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qbbinom(x,t[0], t[1], t[2],l,g);});
}

TEST_CASE("bbinom: unidentified shapes have an exact representative") {
  const std::vector<int> x{0,1,0,1};
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},1);
  const auto o=cppunivariate::outcome(r);
  CHECK(o.kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(o.unique);
  REQUIRE(r.stop_detail.candidates.size()==1);
  CHECK(r.alpha/(r.alpha+r.beta)==.5);
  CHECK(r.logLik==doctest::Approx(-4*std::log(2.)));
}

TEST_CASE("bbinom: a fixed-size comparison keeps the enclosed finite shapes") {
  const std::vector<int> counts{414,860,592,137};
  std::vector<int> x;
  for(std::size_t i=0;i<counts.size();++i)
    x.insert(x.end(),counts[i],static_cast<int>(i));
  const auto r=cppunivariate::bbinom_mle({x.data(),x.size()},3);
  REQUIRE(r.status==cppunivariate::BbinomStatus::ProfileTie);
  REQUIRE(r.stop_detail.candidates.size()==2);
  const auto o=cppunivariate::outcome(r);
  CHECK(o.kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(o.certified);
  CHECK_FALSE(o.uniqueness_known);
  const auto& finite=r.stop_detail.candidates[cppunivariate::comparison_choice(r)];
  REQUIRE(cppunivariate::accurate_point(r,finite));
  REQUIRE(finite.coef.size()==3);
  double ll=0;
  for(int v:x)
    ll+=cppunivariate::distributions::dbbinom(v,3,finite.coef[1],finite.coef[2],true);
  CHECK(finite.loglik_lower==doctest::Approx(ll).epsilon(1e-12));
}

TEST_CASE("bbinom: zero atoms and exact constant-sample size ties") {
  const std::vector<int> zero(4,0), one(4,1);
  for (double n : {0.,kNaN}) for (double a : {1.,kNaN}) for (double b : {1.,kNaN}) {
    const auto result = fit(zero,n,a,b);
    const auto o = cppunivariate::outcome(result);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    const bool shapes_held = std::isfinite(a) && std::isfinite(b);
    CHECK(o.unique == shapes_held);
    if (shapes_held) continue;
    REQUIRE(result.maximizers.size == 1);
    CHECK(std::holds_alternative<cppunivariate::Box>(result.maximizers.pieces[0].value));
    const auto& rows = result.stop_detail.candidates;
    REQUIRE(rows.size() == 2);
    CHECK(rows[0].coef == std::vector<double>{result.size,result.alpha,result.beta});
    CHECK(rows[0].coef != rows[1].coef);
    for (const auto& row : rows) {
      CHECK(row.coef[0] == 0);
      if (std::isfinite(a)) CHECK(row.coef[1] == a);
      if (std::isfinite(b)) CHECK(row.coef[2] == b);
      CHECK(bb_loglik(zero,row.coef[0],row.coef[1],row.coef[2]) == 0);
    }
  }
  const auto tie = fit(one,kNaN,1,2);
  const auto o = cppunivariate::outcome(tie);
  CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
  CHECK(o.certified);
  CHECK_FALSE(o.unique);
  REQUIRE(tie.maximizers.size == 1);
  CHECK(std::holds_alternative<cppunivariate::Points>(tie.maximizers.pieces[0].value));
  const auto& rows = tie.stop_detail.candidates;
  REQUIRE(rows.size() == 2);
  CHECK(rows[0].coef == std::vector<double>{1,1,2});
  CHECK(rows[1].coef == std::vector<double>{2,1,2});
  for (const auto& row : rows)
    CHECK(bb_loglik(one,row.coef[0],row.coef[1],row.coef[2]) == doctest::Approx(tie.logLik));
  CHECK_FALSE(cppunivariate::bbinom_detail::equal_size_ratio(1,1,1,std::nextafter(2.,3.)));
  const auto singleton = fit(one,kNaN,1,1.5);
  CHECK(cppunivariate::outcome(singleton).unique);
  CHECK(singleton.size == 1);
}

TEST_CASE("bbinom fixed size certifies the binomial face at exact equality") {
  const auto result = fit(std::vector<int>{0, 1, 2}, 3, kNaN, kNaN);
  CHECK(result.status == cppunivariate::BbinomStatus::BinomialLimit);
  CHECK(result.iterations == 0);
  CHECK(cppunivariate::outcome(result).certified);
  REQUIRE(result.stop_detail.limit_coef.size() == 2);
  CHECK(result.stop_detail.limit_coef[1] == doctest::Approx(1.0 / 3));
}

// References: dev/validation/silent-failures/counts-a.py, at two precisions.
TEST_CASE("bbinom: masses and tails at large sizes") {
  namespace dd=cppunivariate::distributions;
  struct Row {double x,n,a,b,mass,lower,upper;};
  const std::vector<Row> rows{
      {9999,10000,.3,.2,-3.9748670363425996359,-0.098608273989454756199,-2.3654991263586136562},
      {700,20000,1.5,30,-7.3788816799425837222,-0.77734760444740441844,-0.6154891588285910698},
      {30084,1e5,10,10,-11.80792829364813036,-3.4054254149381605496,-0.033756075784469973979},
      {300000,1e6,10,10,-14.125086780234583645,-3.4248184378104316046,-0.033096900919140673619},
      {300000,1e6,2,5,-13.044989137326033027,-0.54502726804825336843,-0.86708630210001338142},
      {4990000,1e7,1e7,1e7,-21.820915711979244724,-15.927115139924757417,-1.2104359349652952351e-7},
      {132,9e6,4.2e6,3.5e11,-5.8497624201966662461,-0.01102812768812773996,-4.5128152037145031004}};
  for(const auto &t:rows) {
    CAPTURE(t.x);
    CHECK(std::abs(dd::dbbinom(t.x,t.n,t.a,t.b,true)-t.mass)<=1e-12*std::abs(t.mass));
    CHECK(std::abs(dd::pbbinom(t.x,t.n,t.a,t.b,true,true)-t.lower)<=1e-12*std::max(1.,-t.lower));
    CHECK(std::abs(dd::pbbinom(t.x,t.n,t.a,t.b,false,true)-t.upper)<=1e-12*std::max(1.,-t.upper));
    CHECK(dd::pbbinom(t.n-t.x-1,t.n,t.b,t.a,false,true)==doctest::Approx(t.lower).epsilon(1e-12).scale(1));
    CHECK(dd::qbbinom(t.lower,t.n,t.a,t.b,true,true)==t.x);
  }
}

// Exact log gamma values at 60 and 90 digits. With beta = 1 the CDF is
// Gamma(q+1+alpha) Gamma(size+1) / (Gamma(q+1) Gamma(size+1+alpha)).
TEST_CASE("bbinom: sizes from 1e7 to 2^53") {
  namespace d = cppunivariate::distributions;
  CHECK(d::dbbinom(3000000000.0, 10000000000.0, 2.5, 4.0, true) == doctest::Approx(-22.3157152483947477).epsilon(1e-13));
  CHECK(d::dbbinom(500000000000000.0, 1000000000000000.0, 1000000.0, 1000000.0, true) == doctest::Approx(-27.510239004293303).epsilon(1e-13));
  CHECK(d::dbbinom(12.0, 9007199254740992.0, 0.3, 2.0, true) == doctest::Approx(-13.7108797993312206).epsilon(1e-13));
  CHECK(d::pbbinom(7000000000.0, 10000000000.0, 3.5, 1, true, true) == doctest::Approx(-1.24836230344806333).epsilon(1e-12));
  CHECK(std::abs(d::qbbinom(-1.24836230344806333, 10000000000.0, 3.5, 1, true, true) - 7000000000.0) <= 1e-12 * 7000000000.0);
  CHECK(d::pbbinom(1000000000000000.0, 9000000000000000.0, 40.0, 1, true, true) == doctest::Approx(-87.8889830934480464).epsilon(1e-12));
  CHECK(std::abs(d::qbbinom(-87.8889830934480464, 9000000000000000.0, 40.0, 1, true, true) - 1000000000000000.0) <= 1e-12 * 1000000000000000.0);
  CHECK(d::pbbinom(1000.0, 9007199254740992.0, 0.25, 1, true, true) == doctest::Approx(-7.45710511172810284).epsilon(1e-12));
  CHECK(std::abs(d::qbbinom(-7.45710511172810284, 9007199254740992.0, 0.25, 1, true, true) - 1000.0) <= 1e-12 * 1000.0);
  CHECK(std::isnan(d::pbbinom(3, 0x1p54, 2, 3, true, false)));
}
