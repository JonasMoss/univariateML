// Fits that once returned a worse point, an unsupported point or too few
// digits without saying so. References come from
// dev/validation/silent-failures/fits.py.
#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"

#include "cppunivariate/distributions/bbinom/mle.hpp"
#include "cppunivariate/distributions/betapr/mle.hpp"
#include "cppunivariate/distributions/burr/mle.hpp"
#include "cppunivariate/distributions/dgamma/mle.hpp"
#include "cppunivariate/distributions/fpareto/mle.hpp"
#include "cppunivariate/distributions/gpd/dpqr.hpp"
#include "cppunivariate/distributions/gpd/mle.hpp"
#include "cppunivariate/distributions/huber/mle.hpp"
#include "cppunivariate/distributions/hyper/mle.hpp"
#include "cppunivariate/distributions/invburr/mle.hpp"
#include "cppunivariate/distributions/invpareto/mle.hpp"
#include "cppunivariate/distributions/logitnorm/mle.hpp"
#include "cppunivariate/distributions/lomax/mle.hpp"
#include "cppunivariate/distributions/nhyper/mle.hpp"
#include "cppunivariate/distributions/pareto2/mle.hpp"
#include "cppunivariate/distributions/pareto4/mle.hpp"
#include "cppunivariate/distributions/slash/mle.hpp"
#include "cppunivariate/distributions/st/mle.hpp"

#include <algorithm>
#include <cmath>
#include <random>
#include <vector>

#include "fit_regression_reference.inc"

namespace {
namespace um = cppunivariate;
um::span view(const std::vector<double>& x) { return {x.data(), x.size()}; }
void close(double value, double reference, double tol = 1e-10) {
  CHECK(std::abs(value - reference) <= tol * std::max(1.0, std::abs(reference)));
}
void relative(double value, double reference, double tol = 1e-10) {
  CHECK(std::abs(value / reference - 1) <= tol);
}
std::vector<double> wide_sample() {
  std::vector<double> x(10, 1.0);
  x.insert(x.end(), 10, 10000.0);
  x.insert(x.end(), 2, 1e-6);
  return x;
}
}  // namespace

TEST_CASE("lomax: the polished fit stays at the certified peak") {
  const std::vector<double> small{1e-8, 1, 1, 7};
  const auto r = um::lomax_mle(view(small), 1e-10, 1000);
  REQUIRE(r.status == um::LomaxStatus::Ok);
  relative(r.lambda, ref_lomax_small[0]);
  relative(r.kappa, ref_lomax_small[1]);
  close(r.logLik, ref_lomax_small[2]);

  const auto wide = wide_sample();
  const auto w = um::lomax_mle(view(wide), 1e-10, 1000);
  REQUIRE(w.status == um::LomaxStatus::Ok);
  relative(w.lambda, ref_lomax_wide[0]);
  relative(w.kappa, ref_lomax_wide[1]);
  close(w.logLik, ref_lomax_wide[2]);
}

TEST_CASE("lomax: extreme rates are equivariant under powers of two") {
  const std::vector<double> small{1e-8, 1, 1, 7};
  for (int power : {-900, -300, -40, 40, 300, 900}) {
    CAPTURE(power);
    auto x = small;
    for (double& v : x) v = std::ldexp(v, power);
    const auto r = um::lomax_mle(view(x), 1e-10, 1000);
    REQUIRE(r.status == um::LomaxStatus::Ok);
    relative(std::ldexp(r.lambda, power), ref_lomax_small[0]);
    relative(r.kappa, ref_lomax_small[1]);
  }
}

TEST_CASE("lomax members of larger families reach the same peak") {
  const auto x = wide_sample();
  std::vector<double> inverse;
  double jacobian = 0;
  for (double v : x) {
    inverse.push_back(1 / v);
    jacobian += 2 * std::log(v);
  }
  const double shape = ref_lomax_wide[1], ll = ref_lomax_wide[2];
  const double scale = 1 / ref_lomax_wide[0];

  const auto pareto2 = um::pareto2_mle(view(x), 0, 1e-10, 1000);
  REQUIRE(pareto2.status == um::Pareto2Status::Ok);
  relative(pareto2.shape, shape);
  relative(pareto2.scale, scale);
  close(pareto2.logLik, ll);

  const auto burr = um::burr_mle_holds(view(x), NAN, 1, NAN, 1e-10, 1000);
  REQUIRE(burr.status == um::BurrStatus::Ok);
  relative(burr.shape1, shape);
  relative(burr.scale, scale);
  close(burr.logLik, ll);

  const auto pareto4 = um::pareto4_mle(view(x), 0, 1e-10, 1000, NAN, NAN, 1);
  REQUIRE(pareto4.status == um::BurrStatus::Ok);
  relative(pareto4.shape1, shape);
  relative(pareto4.scale, scale);
  close(pareto4.logLik, ll);

  const auto betapr = um::betapr_mle_holds(view(x), 1, NAN, NAN, 1e-10, 2000);
  REQUIRE(betapr.status == um::BetaPrimeStatus::Ok);
  relative(betapr.beta, shape);
  relative(betapr.scale, scale);
  close(betapr.logLik, ll);

  const auto fpareto = um::fpareto_mle(view(x), 0, 1e-10, 1000, NAN, 1, 1);
  REQUIRE(fpareto.status == um::FparetoStatus::Ok);
  relative(fpareto.shape1, shape);
  close(fpareto.logLik, ll);

  const auto invpareto = um::invpareto_mle(view(inverse), 1e-10, 1000);
  REQUIRE(um::outcome(invpareto).kind == um::OutcomeKind::Estimate);
  relative(invpareto.shape, shape);
  close(invpareto.logLik, ll + jacobian);

  const auto invburr = um::invburr_mle_holds(view(inverse), NAN, 1, NAN, 1e-10, 1000);
  REQUIRE(um::outcome(invburr).kind == um::OutcomeKind::Estimate);
  relative(invburr.shape1, shape);
  close(invburr.logLik, ll + jacobian);
}

TEST_CASE("gpd: the uniform fit covers its largest observation") {
  // The excess 0.939+0.423 rounds down, so mu+sigma fell short of the maximum.
  const std::vector<double> hunted{0.939, 0.381, 0.217};
  std::mt19937_64 rng(20261222);
  std::uniform_real_distribution<double> unit(-1, 1);
  for (int i = 0; i < 2000; ++i) {
    std::vector<double> x = hunted;
    double mu = -0.423;
    if (i > 0) {
      x.assign(2 + i % 5, 0);
      const double scale = std::ldexp(1.0, i % 41 - 20);
      for (double& v : x) v = std::round(unit(rng) * 1000) / 1000 * scale;
      mu = *std::min_element(x.begin(), x.end()) - std::round((1 + unit(rng)) * 500 + 1) / 1000 * scale;
    }
    const double largest = *std::max_element(x.begin(), x.end());
    CAPTURE(i);
    for (const auto& r : {um::gpd_mle(view(x), 1e-10, 200, mu),
                          um::gpd_mle(view(x), 1e-10, 200, mu, -1)}) {
      REQUIRE(r.status == um::GpdStatus::Ok);
      double ll = 0;
      for (double v : x) ll += um::distributions::dgpd(v, mu, r.sigma, r.xi, true);
      REQUIRE(std::isfinite(ll));
      close(r.logLik, ll);
      if (r.xi != -1) continue;
      // The next smaller scale falls short of the exact excess. The density
      // may still accept it when mu+scale rounds onto the observation.
      const double less = std::nextafter(r.sigma, 0.0);
      CHECK(um::special::support_residual(largest, mu, less, -1) < 0);
    }
  }
}

TEST_CASE("gpd: a held scale just short of the excess is not a uniform fit") {
  const std::vector<double> x{0.939, 0.381, 0.217};
  const double short_scale = 0.939 + 0.423;
  REQUIRE(um::distributions::dgpd(0.939, -0.423, short_scale, -1, true) == -INFINITY);
  const auto all_held = um::gpd_mle(view(x), 1e-10, 200, -0.423, -1, short_scale);
  CHECK(um::outcome(all_held).kind != um::OutcomeKind::Estimate);
  const auto free_shape = um::gpd_mle(view(x), 1e-10, 200, -0.423, NAN, short_scale);
  REQUIRE(free_shape.status == um::GpdStatus::Ok);
  CHECK(free_shape.xi > -1);
  for (double v : x)
    CHECK(std::isfinite(um::distributions::dgpd(v, -0.423, short_scale, free_shape.xi, true)));
}

TEST_CASE("gpd: all-held likelihoods follow the density at a finite endpoint") {
  const std::vector<double> x{0.041, -0.28, 0.559, 0.654};
  double sigma = 0.9 * (0.654 + 0.542);
  for (int j = 0; j < 4; ++j) sigma = std::nextafter(sigma, 0.0);
  int supported = 0;
  for (int j = 0; j < 9; ++j, sigma = std::nextafter(sigma, 9.0)) {
    CAPTURE(j);
    double ll = 0;
    for (double v : x) ll += um::distributions::dgpd(v, -0.542, sigma, -0.9, true);
    const auto r = um::gpd_mle(view(x), 1e-10, 200, -0.542, -0.9, sigma);
    const bool estimate = um::outcome(r).kind == um::OutcomeKind::Estimate;
    CHECK(estimate == std::isfinite(ll));
    if (estimate) { ++supported; CHECK(r.logLik == ll); }
  }
  CHECK(supported > 0);
  CHECK(supported < 9);
}

TEST_CASE("logitnorm: log odds keep their digits at both ends") {
  const double one = 1 - std::ldexp(1.0, -53);
  const auto check = [](std::vector<double> x, const double* reference) {
    std::sort(x.begin(), x.end());
    do {
      const auto r = um::logitnorm_mle(view(x));
      REQUIRE(um::outcome(r).kind == um::OutcomeKind::Estimate);
      relative(r.mu, reference[0], 1e-14);
      relative(r.sigma, reference[1], 1e-14);
    } while (std::next_permutation(x.begin(), x.end()));
  };
  check({0.3, 0.6, 0.999999999999}, ref_logitnorm_near_one);
  check({0.25, 0.5, one}, ref_logitnorm_last_double);
  check({one, 1 - std::ldexp(1.0, -52), 1 - std::ldexp(1.0, -40)}, ref_logitnorm_all_near_one);
  check({1e-300, 0.5, one}, ref_logitnorm_both_ends);
}

TEST_CASE("slash: reflected maxima are returned together") {
  struct Pair { std::vector<double> x; double sigma; const double* reference; };
  for (const auto& c : {Pair{{-40, 40}, 2.5, ref_slash_pair}, Pair{{-10, -9, 9, 10}, 1, ref_slash_four}}) {
    const auto r = um::slash_mle(view(c.x), 1e-10, 500, c.sigma);
    REQUIRE(r.status == um::SlashStatus::Ok);
    const auto o = um::outcome(r);
    CHECK(o.certified);
    CHECK(o.uniqueness_known);
    CHECK_FALSE(o.unique);
    close(std::abs(r.mu), c.reference[0]);
    close(r.logLik, c.reference[1]);
    auto set = r.maximizers;
    REQUIRE(set.seal() == um::MaxsetStatus::Ok);
    CHECK(set.contains({{r.mu, c.sigma}}));
    CHECK(set.contains({{-r.mu, c.sigma}}));
  }
}

TEST_CASE("slash: uniqueness is claimed only where one peak dominates") {
  const auto single = [](const std::vector<double>& x, double sigma) {
    const auto o = um::outcome(um::slash_mle(view(x), 1e-10, 500, sigma));
    return o.kind == um::OutcomeKind::Estimate && o.uniqueness_known && o.unique;
  };
  CHECK(single({-40, 40}, 25));
  CHECK(single({-40, 40}, NAN));
  CHECK(single({1, 2, 3, 4, 7, -3, 2.2, 1.7, 30}, NAN));
  CHECK(single({-40, 40, 41}, 2.5));
  // Broken symmetry by one part in 1e15 leaves the comparison undecided.
  const auto o = um::outcome(um::slash_mle(
      view(std::vector<double>{-40, std::nextafter(40.0, 50.0), -39, 39}), 1e-10, 500, 2.5));
  CHECK(o.kind == um::OutcomeKind::Estimate);
  CHECK_FALSE(o.uniqueness_known);
}

TEST_CASE("hyper: an unfinished search names the better limit or a sensible urn") {
  const std::vector<double> spread{600, 300, 600};
  const auto r = um::hyper_mle(view(spread), NAN, NAN, NAN);
  CHECK(um::outcome(r).kind == um::OutcomeKind::Budget);
  CHECK(r.stop_detail.limit_model == um::StopModel::Pois);
  close(r.stop_detail.limit_loglik, ref_hyper_poisson[1]);

  const std::vector<double> ridge{206, 201, 201, 206, 211, 196, 196, 211};
  const auto b = um::hyper_mle(view(ridge), NAN, NAN, NAN);
  CHECK_FALSE(um::outcome(b).certified);
  CHECK(std::max(b.logLik, b.stop_detail.limit_loglik) >= ref_hyper_binomial[0] - 1e-8);

  // The first urn loses to a binomial face, which itself loses to Poisson.
  const std::vector<double> dispersed{421, 266, 1474, 409, 285, 129, 315, 88, 268};
  const auto d = um::hyper_mle(view(dispersed), NAN, NAN, NAN);
  CHECK(um::outcome(d).kind == um::OutcomeKind::Budget);
  CHECK(d.stop_detail.limit_model == um::StopModel::Pois);
  close(d.stop_detail.limit_loglik, ref_hyper_dispersed[1]);

  const std::vector<double> counts{3644, 3650, 3602, 3574, 3562, 3601, 3565, 3550};
  const auto h = um::hyper_mle(view(counts), NAN, 20000, NAN);
  REQUIRE(h.status == um::HyperStatus::Ok);
  CHECK_FALSE(um::outcome(h).certified);
  CHECK(h.logLik >= ref_hyper_held[0] - 1e-8);
}

TEST_CASE("bbinom: the unbounded size search certifies limits and remote maxima") {
  // The old searches stopped at sizes 3000, 579 and 462, below larger sizes
  // that in turn stay below the negative binomial limit.
  const auto losing = [](const std::vector<int>& x, double alpha, double limit) {
    const auto r = um::bbinom_mle({x.data(), x.size()}, NAN, 1e-10, 500, alpha, NAN);
    CHECK(um::outcome(r).kind == um::OutcomeKind::Limit);
    CHECK(um::outcome(r).certified);
    CHECK(r.stop_detail.limit_model == um::StopModel::Nbinom);
    close(r.stop_detail.limit_loglik, limit);
    CHECK(r.logLik < r.stop_detail.limit_loglik);
  };
  losing({0, 3000, 0, 0}, 1.36, ref_bbinom_limit_wide[0]);
  losing({18, 18, 17, 17, 21, 21, 80, 80}, 2.01, ref_bbinom_limit_pairs[0]);
  losing({0, 14, 3}, 2.61, ref_bbinom_limit_three[0]);

  const std::vector<int> x{107, 93, 134, 116, 57, 77, 236, 117};
  const auto r = um::bbinom_mle({x.data(), x.size()}, NAN, 1e-10, 500, 5, NAN);
  REQUIRE(r.status == um::BbinomStatus::Ok);
  CHECK(um::outcome(r).certified);
  CHECK(r.size == 1556);
  relative(r.beta, ref_bbinom_large_size[0]);
  close(r.logLik, ref_bbinom_large_size[1]);
  CHECK(r.logLik > r.stop_detail.limit_loglik);

  const std::vector<int> tall{2,4,0,1,4,0,1,2,1,4,3,3,0,1,0,0};
  const auto far=um::bbinom_mle({tall.data(),tall.size()},NAN,1e-10,500,NAN,1e9);
  REQUIRE(far.status == um::BbinomStatus::Ok);
  CHECK(um::outcome(far).certified);
  CHECK(far.size == 564234131);
  relative(far.alpha,ref_bbinom_beyond_cap[0]);
  close(far.logLik,ref_bbinom_beyond_cap[1]);
  CHECK(far.logLik > ref_bbinom_last_size[1]);
}

TEST_CASE("nhyper: an unfinished urn search names the better limit or a far urn") {
  const std::vector<double> remote{5, 9, 2, 10, 5, 6, 5000};
  const auto r = um::nhyper_mle(view(remote), NAN, NAN, NAN);
  CHECK(um::outcome(r).kind == um::OutcomeKind::Budget);
  CHECK(r.stop_detail.limit_model == um::StopModel::ShiftedNbinom);
  close(r.stop_detail.limit_loglik, ref_nhyper_limit[0]);
  CHECK(r.logLik < r.stop_detail.limit_loglik);

  const std::vector<double> x{293, 208, 240, 164, 240, 210};
  const auto urn = um::nhyper_mle(view(x), NAN, NAN, NAN);
  REQUIRE(urn.status == um::NhyperStatus::Ok);
  CHECK_FALSE(um::outcome(urn).certified);
  CHECK(urn.logLik >= ref_nhyper_urn[0] - 1e-9);

  const std::vector<double> pair{1, 2};
  const auto held = um::nhyper_mle(view(pair), NAN, 1e7, NAN);
  REQUIRE(held.status == um::NhyperStatus::Ok);
  CHECK(held.m == 6666667);
  close(held.logLik, ref_nhyper_held_population[0]);
}

TEST_CASE("st: remote observations do not hide the peak at the others") {
  const auto check = [](std::vector<double> x, const double* reference) {
    for (const double sign : {1., -1.}) {
      const auto r = um::st_mle(view(x));
      REQUIRE(r.status == um::StStatus::Ok);
      relative(r.xi, sign * reference[0], 1e-9);
      relative(r.omega, reference[1], 1e-9);
      relative(r.alpha, sign * reference[2], 1e-9);
      CHECK(r.nu == 1);
      close(r.logLik, reference[3]);
      for (double& v : x) v = -v;
    }
  };
  check({9392571.27868359, -557518653.7759775, -0.008409514540374379, -4.840389417537837e-06,
         0.003019329670436972, 1.2488850058007859}, ref_st_wide);
  check({4.272969014346637, 0.08543790745198777, 148291.48893512337, 4.292863771906657,
         4.2635992788520065}, ref_st_outlier);
}

TEST_CASE("dgamma: concentrated samples are certified by score signs") {
  const std::vector<double> twenty{20, 19, 19, 20, 21, 18, 18, 21};
  const std::vector<double> ninety{94, 92, 92, 94, 93, 93, 93, 93};
  const auto check = [](const std::vector<double>& x, const double* reference) {
    const auto r = um::dgamma_mle(view(x));
    REQUIRE(r.status == um::DgammaStatus::Ok);
    const auto o = um::outcome(r);
    CHECK(o.certified);
    CHECK(o.unique);
    relative(r.shape, reference[0]);
    relative(r.rate, reference[1]);
    close(r.logLik, reference[2]);
  };
  check(twenty, ref_dgamma_twenty);
  check(ninety, ref_dgamma_ninety);
}

TEST_CASE("huber: a wide sample keeps its fit with a heap ordered cover") {
  const std::vector<double> x{10.071591095896922, -3.6667479087431887, 50509.72891452348,
                              -6.336611342808167};
  const auto r = um::huber_mle(view(x), 1e-10, 200, NAN);
  REQUIRE(r.status == um::HuberStatus::Ok);
  relative(r.mu, 3.202421593576867, 1e-9);
  relative(r.sigma, 294.6284331408768, 1e-9);
  relative(r.epsilon, 0.02332314314731514, 1e-9);
}
