// Run with check.py, which also repeats this test in binary64 arithmetic.
#include "dpqr.hpp"
#include <cassert>
#include <cmath>
#include <limits>

namespace dist = cppunivariate::distributions;
namespace fk = cppunivariate::fkml;

struct CountingDraw {
  int count = 0;
  double runif(double, double) { ++count; return 0.5; }
};

bool close(double observed, double expected) {
  return std::abs(observed / expected - 1) < 5e-13;
}

int main() {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double inf = std::numeric_limits<double>::infinity();
  const double large = std::numeric_limits<double>::max();
  const double tiny = std::numeric_limits<double>::denorm_min();

  CountingDraw draw;
  for (double shape : {nan, inf, -inf, -1.01, 1.01}) {
    assert(std::isnan(dist::rfkml(draw, 0, 1, shape, 0)));
    assert(std::isnan(dist::pfkml(1, 0, 1, 0, shape)));
    assert(!fk::to_median_iqr({0, 1}, shape, 0));
    assert(!fk::from_median_iqr({0, 1}, 0, shape));
  }
  for (double scale : {nan, inf, -inf, 0., -1.}) {
    assert(std::isnan(dist::rfkml(draw, 0, scale)));
    assert(std::isnan(dist::dfkml(0, 0, scale)));
    assert(!fk::from_median_iqr({0, scale}, 0, 0));
  }
  assert(draw.count == 0);
  assert(std::isnan(dist::qfkml(nan)));
  assert(std::isnan(dist::qfkml(-0.1)));
  assert(std::isnan(dist::qfkml(1.1)));
  assert(std::isnan(dist::qfkml(0.1, 0, 1, 0, 0, false, true)));
  assert(std::isnan(dist::dfkml(nan)));
  assert(std::isnan(dist::pfkml(nan)));
  assert(!fk::to_median_iqr({0, large}, -1, -1));
  assert(!fk::from_median_iqr({0, tiny}, -1, -1));

  assert(dist::qfkml(0, 1, 2, .5, 0) == -3);
  assert(dist::qfkml(1, 1, 2, .5, 0) == inf);
  assert(dist::qfkml(-inf, 1, 2, .5, 0, false, true) == inf);
  assert(dist::dfkml(-3, 1, 2, .5, 0) == 0);
  assert(dist::dfkml(-1, 1, 2, 1, -1) == .25);
  assert(dist::dfkml(3, 1, 2, -1, 1) == .25);
  assert(dist::dfkml(std::nextafter(3., inf), 1, 2, -1, 1) == 0);
  assert(dist::pfkml(-inf) == 0 && dist::pfkml(inf) == 1);
  assert(dist::pfkml(3, 1, 2, -1, 1, false, true) == -inf);

  // A subnormal exponent should give the logistic limit at body probabilities.
  assert(close(dist::qfkml(.25, 0, 1, tiny, -tiny), -std::log(3.)));
  const auto normal = fk::to_median_iqr({0, 1}, tiny, -tiny);
  assert(normal && close(normal->iqr, 2 * std::log(3.)));
  // At 0 the derivative of T_a(1/2) with respect to a is log(2)^2/2.
  const double shift = std::log(2.) * std::log(2.) / 2;
  assert(close(dist::qfkml(.5, 0, 1e30, 1e-30, 0), shift));
  const auto shifted = fk::from_median_iqr({0, 2e30 * std::log(3.)}, 1e-30, 0);
  assert(shifted && close(shifted->mu, -shift));

  // Round trips whose standardization or unscaled power exceeds binary64.
  const double x = dist::qfkml(-1000, 0, 1e-300, -1, .5, true, true);
  assert(close(x, -std::exp(1000 + std::log(1e-300))));
  assert(close(dist::pfkml(x, 0, 1e-300, -1, .5, true, true), -1000));
  assert(close(dist::dfkml(x, 0, 1e-300, -1, .5, true), -2000 - std::log(1e-300)));
  assert(close(dist::pfkml(-large, large, large, 0, 0), 1 / (1 + std::exp(2.))));
  // Nonzero observation immediately above a zero endpoint.
  const double z = dist::qfkml(-1000, 1e300, 1e300, 1, 0, true, true);
  assert(close(z, 2 * std::exp(std::log(1e300) - 1000)));
  assert(close(dist::pfkml(z, 1e300, 1e300, 1, 0, true, true), -1000));
}
