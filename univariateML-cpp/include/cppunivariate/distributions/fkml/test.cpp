#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/fkml/dpqr.hpp"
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
