#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/hyperbolic/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>

TEST_CASE("hyperbolic: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("hyperbolic",
      [](double x, const std::vector<double>& p, bool log) {
        return cppunivariate::distributions::dhyperbolic(x, p[0], p[1], p[2], p[3], log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::phyperbolic(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::qhyperbolic(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](cppunivariate::distributions::StdRng<>& rng, const std::vector<double>& p) {
        return cppunivariate::distributions::rhyperbolic(rng, p[0], p[1], p[2], p[3]);
      });
}
