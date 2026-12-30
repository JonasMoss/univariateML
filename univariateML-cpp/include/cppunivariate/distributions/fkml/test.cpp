#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/fkml/dpqr.hpp"
#include "cppunivariate/distributions/fkml/global_uniform.hpp"
#include "cppunivariate/distributions/fkml/restricted.hpp"
#include "cppunivariate/distributions/tlambda/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>

TEST_CASE("fkml: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("fkml",
      [](double x, const std::vector<double>& p, bool log) {
        return cppunivariate::distributions::dfkml(x, p[0], p[1], p[2], p[3], log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::pfkml(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::qfkml(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](cppunivariate::distributions::StdRng<>& rng, const std::vector<double>& p) {
        return cppunivariate::distributions::rfkml(rng, p[0], p[1], p[2], p[3]);
      });
}

TEST_CASE("fkml: Tukey diagonal, asymmetric reflection and sampling") {
  namespace d = cppunivariate::distributions;
  for (double a : {-1., -.5, 0., .14, .5, 1.}) {
    for (double p : {.001, .25, .5, .9, .99}) {
      const double x = d::qfkml(p, .5, 2, a, a);
      CHECK(x == doctest::Approx(d::qtlambda(p, .5, 2, a)).epsilon(1e-12));
      CHECK(d::dfkml(x, .5, 2, a, a) ==
            doctest::Approx(d::dtlambda(x, .5, 2, a)).epsilon(1e-12));
      const double y = d::qfkml(p, .5, 2, a, .7);
      CHECK(y == -d::qfkml(p, -.5, 2, .7, a, false));
      CHECK(d::pfkml(-y, -.5, 2, .7, a, false) == doctest::Approx(p).epsilon(1e-12));
    }
  }
  d::StdRng<> draw(114), control(114);
  for (int i = 0; i < 200; ++i) {
    const double u = control.runif(0, 1);
    CHECK(d::rfkml(draw, .5, 2, -.5, .75) == d::qfkml(u, .5, 2, -.5, .75));
  }
}

TEST_CASE("fkml: support, invalid inputs and extreme scaling") {
  namespace d = cppunivariate::distributions;
  const double inf = std::numeric_limits<double>::infinity();
  CHECK(d::qfkml(0, 1, 2, .5, 1) == -3);
  CHECK(d::qfkml(1, 1, 2, .5, 1) == 3);
  CHECK(d::dfkml(-3, 1, 2, .5, 1) == 0);
  CHECK(d::dfkml(3, 1, 2, .5, 1) == .25);
  CHECK(d::dfkml(std::nextafter(3., inf), 1, 2, .5, 1) == 0);
  CHECK(std::isnan(d::qfkml(.1, 0, 1, 0, 0, true, true)));
  CHECK(std::isnan(d::pfkml(0, 0, 0, 0, 0)));
  CHECK(std::isnan(d::dfkml(0, 0, 1, 0, 1.1)));
  const double x = d::qfkml(-1000, 0, 1e-300, -1, .5, true, true);
  CHECK(std::isfinite(x));
  CHECK(d::pfkml(x, 0, 1e-300, -1, .5, true, true) == doctest::Approx(-1000).epsilon(1e-12));
}

TEST_CASE("fkml: all hold patterns distinguish feasible fits from scale collapse") {
  namespace fk = cppunivariate::fkml;
  typedef fk::HoldCase Case;
  const auto decide = [](std::initializer_list<double> x, const fk::Holds& h) {
    return fk::classify_holds({x.begin(), x.size()}, h);
  };
  for (int mask = 1; mask < 16; ++mask) {
    fk::Holds h{0., 1., -.5, -.5};
    if (mask & 1) h.mu.reset();
    if (mask & 2) h.sigma.reset();
    if (mask & 4) h.a.reset();
    if (mask & 8) h.b.reset();
    CHECK(decide({-2., 1., 3.}, h).kind == Case::attained);
    CHECK(decide({0., -0., 0., 1.}, h).kind == (h.sigma ? Case::attained : Case::unbounded));
  }
  CHECK(decide({0.}, {0., 1., 0., 0.}).kind == Case::invalid);
  CHECK(decide({0., 0., 1., 3.}, {}).kind == Case::needs_comparison);
  CHECK(decide({0., 0., 4., 5.}, {}).kind == Case::attained);
  const auto second = decide({3., 1., 1., 3.}, {{}, {}, -1., 1.});
  CHECK(second.kind == Case::needs_comparison);
  CHECK(second.level == 3.);
}

TEST_CASE("fkml: support and collapse signs at adjacent binary64 values") {
  namespace fk = cppunivariate::fkml;
  typedef fk::HoldCase Case;
  const auto free = std::nullopt;
  const auto decide = [](std::initializer_list<double> x, const fk::Holds& h) {
    return fk::classify_holds({x.begin(), x.size()}, h).kind;
  };
  const double big = std::numeric_limits<double>::max();
  const double tiny = std::numeric_limits<double>::denorm_min();
  CHECK(decide({-tiny}, {big, big, 1., free}) == Case::infeasible);
  CHECK(decide({0.}, {big, big, 1., free}) == Case::attained);
  CHECK(decide({-big, big}, {free, big, 1., 1.}) == Case::attained);
  CHECK(decide({-big, big}, {free, std::nextafter(big, 0.), 1., 1.}) == Case::infeasible);
  CHECK(decide({-2., 1.}, {free, 1., .5, 1.}) == Case::infeasible);
  CHECK(decide({std::nextafter(-2., 0.), 1.}, {free, 1., .5, 1.}) == Case::attained);
  const auto ties = {-1., 0., 0., 0., 1.};
  CHECK(decide(ties, {free, free, -.5, -1.}) == Case::needs_comparison);
  CHECK(decide(ties, {free, free, std::nextafter(-.5, -1.), -1.}) == Case::unbounded);
  CHECK(decide(ties, {free, free, std::nextafter(-.5, 0.), -1.}) == Case::attained);
}

TEST_CASE("fkml: the uniform sufficient tests use exact sample widths") {
  const auto wins = [](std::initializer_list<double> x) {
    return cppunivariate::fkml::global_uniform::wins({x.begin(), x.size()});
  };
  const double big = std::numeric_limits<double>::max();
  CHECK(wins({big, -big, big, -big}));
  CHECK(wins({-1., 0., 1.}));
  CHECK_FALSE(wins({0., 0., 0., 1.}));
  CHECK_FALSE(wins({-1., 0., 0., 0., 1.}));
}

TEST_CASE("fkml: certified uniforms preserve ties and distinguish a singleton") {
  namespace fk = cppunivariate::fkml;
  const auto x = {0., 1., 2.};
  const cppunivariate::span observations{x.begin(), x.size()};
  const auto interval = fk::fit_restricted(observations, {{}, 2., {}, {}});
  REQUIRE(interval.status == fk::FitStatus::uniform_interval);
  CHECK(outcome(interval).certified);
  CHECK_FALSE(outcome(interval).unique);
  CHECK(interval.mu_lower == 0.);
  CHECK(interval.mu_upper == 2.);
  const auto point = fk::fit_restricted(observations, {{}, 1., {}, {}});
  REQUIRE(point.status == fk::FitStatus::exact_uniform);
  CHECK(point.mu == 1.);
  CHECK(outcome(point).unique);
  const auto free = fk::fit_restricted(observations, {});
  CHECK(free.status == fk::FitStatus::exact_uniform);
  CHECK(free.sigma == 1.);
}

TEST_CASE("fkml: restricted search keeps the budget and certificate separate") {
  namespace fk = cppunivariate::fkml;
  const auto x = {-2., -1., -.25, 0., .5, 1., 3.};
  const cppunivariate::span observations{x.begin(), x.size()};
  const auto budget = fk::fit_restricted(observations, {}, 1e-10, 1);
  CHECK(budget.status == fk::FitStatus::budget);
  CHECK(budget.evaluations == 1);
  CHECK_FALSE(std::isfinite(budget.loglik));
  const fk::Holds logistic{{}, {}, 0., 0.};
  const auto joint = fk::fit_restricted(observations, logistic);
  CHECK(joint.evaluations <= 5000);
  CHECK(joint.a == 0.);
  CHECK(joint.b == 0.);
  CHECK(std::isfinite(joint.loglik));
  const bool wide = std::numeric_limits<long double>::is_iec559 &&
                    std::numeric_limits<long double>::digits >= 64;
  CHECK(outcome(joint).certified == wide);
  const auto narrow = fk::fit_restricted(observations, logistic, 1e-20);
  CHECK_FALSE(outcome(narrow).certified);
}
