// Text interface for check.py. All input probabilities are log tails.
#include <cppunivariate/distributions/fkml/coordinates.hpp>
#include <cppunivariate/distributions/fkml/dpqr.hpp>
#include <cppunivariate/special/special.hpp>
#include <cppunivariate/distributions/tlambda/dpqr.hpp>
#include <iomanip>
#include <iostream>

namespace dist = cppunivariate::distributions;
namespace fk = cppunivariate::fkml;
struct FixedDraw {
  double runif(double, double) { return .375; }
};

int main() {
  if (fk::from_median_iqr({0, 0}, 0, 0) || fk::to_median_iqr({0, 1}, 0, 2))
    return 1;
  std::cout << std::setprecision(17);
  double a, b, lp, x;
  bool lower;
  while (std::cin >> a >> b >> lp >> lower >> x) {
    const auto params = fk::from_median_iqr({.75, 2.5}, a, b);
    if (!params) return 2;
    const auto back = fk::to_median_iqr(*params, a, b);
    if (!back) return 3;
    FixedDraw rng;
    const double q = dist::qfkml(lp, 0, 1, a, b, lower, true);
    std::cout << q << ' ' << dist::pfkml(x, 0, 1, a, b, lower, true)
              << ' ' << dist::dfkml(x, 0, 1, a, b, true)
              << ' ' << dist::pfkml(x, 0, 1, a, b)
              << ' ' << dist::dfkml(x, 0, 1, a, b)
              << ' ' << dist::rfkml(rng, params->mu, params->sigma, a, b)
              << ' ' << back->median << ' ' << back->iqr
              << ' ' << (a == b ? dist::qtlambda(lp, 0, 1, a, lower, true) : q)
              << ' ' << dist::qfkml(lp, 0, 1, b, a, !lower, true) << '\n';
  }
}
