#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/hyperbolic/dpqr.hpp"
#include "cppunivariate/distributions/hyperbolic/conditional.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>
#include "probability_tests.hpp"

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

TEST_CASE("hyperbolic: conditional MLEs agree with the direct 60-digit scores") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> data{-3,-1,0,.25,1,2,6};
  const cppunivariate::span x{data.data(),data.size()};
  const auto check = [&](double a, double b, double m,
                         double expected_a, double expected_b, double expected_m) {
    const auto r = h::conditional_fit(x,a,b,1.3,m);
    REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
    CHECK(cppunivariate::outcome(r).certified);
    CHECK(cppunivariate::outcome(r).unique);
    CHECK(r.delta == 1.3);
    CHECK(std::abs(r.alpha-expected_a) < 1e-12);
    CHECK(std::abs(r.beta-expected_b) < 1e-12);
    CHECK(std::abs(r.mu-expected_m) < 1e-12);
    if (std::isfinite(a)) CHECK(r.alpha == a);
    if (std::isfinite(b)) CHECK(r.beta == b);
    if (std::isfinite(m)) CHECK(r.mu == m);
    double ll = 0;
    for (double xi : x)
      ll += cppunivariate::distributions::dhyperbolic(xi,r.alpha,r.beta,r.delta,r.mu,true);
    CHECK(std::abs(r.logLik-ll) < 1e-12);
  };
  check(2,.5,.25,2,.5,.25);
  check(NAN,NAN,.25,.62926938134296122,.07693414130359175,.25);
  check(NAN,.5,.25,1.08605891105676605,.5,.25);
  check(2,NAN,.25,2,.45784100409599245,.25);
  check(2,.5,NAN,2,.5,-.27961129893639153);
  check(NAN,0,NAN,.60807001818923261,0,.43784306687508325);
}

TEST_CASE("hyperbolic: distinguish fixed inputs, limits and exhausted solves") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> data{2,2,2,-1,NAN};
  const cppunivariate::span tied{data.data(),3}, x{data.data(),4};
  const auto reason = [](const cppunivariate::HyperbolicResult& r) {
    return cppunivariate::outcome(r).reason;
  };
  CHECK(reason(h::conditional_fit(tied,NAN,NAN,1,0)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,2)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,NAN)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,0)) == cppunivariate::OutcomeReason::None);
  CHECK(reason(h::conditional_fit(tied,2,NAN,1,2)) == cppunivariate::OutcomeReason::None);
  CHECK(reason(h::conditional_fit(x,NAN,NAN,NAN,NAN)) == cppunivariate::OutcomeReason::Unsupported);
  CHECK(reason(h::conditional_fit(x,1,NAN,1,NAN)) == cppunivariate::OutcomeReason::Unsupported);
  CHECK(reason(h::conditional_fit(x,1,-1,1,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit(x,1,0,0,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit(x,NAN,1,1,0,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit({},1,0,1,0)) == cppunivariate::OutcomeReason::InvalidInput);
  CHECK(reason(h::conditional_fit({data.data(),5},1,0,1,0)) == cppunivariate::OutcomeReason::InvalidInput);
  const auto capped = h::conditional_fit(x,NAN,0,1,NAN,1e-10,1);
  CHECK(reason(capped) == cppunivariate::OutcomeReason::NoConvergence);
  CHECK(capped.iterations == 1);
  const auto tight = h::conditional_fit(x,NAN,NAN,1,0,1e-18);
  CHECK(reason(tight) == cppunivariate::OutcomeReason::Tolerance);
  CHECK(tight.stop_detail.candidates.size() == 1);
}

TEST_CASE("hyperbolic: conditional roots retain scale, reflection and near ties") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  for (double scale : {1e-110,1.,1e110}) {
    std::vector<double> x{-3,-1,0,.25,1,2,6};
    for (double& xi : x) xi *= -scale;
    const auto r = h::conditional_fit({x.data(),x.size()},NAN,NAN,1.3*scale,-.25*scale);
    REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
    CHECK(std::abs(r.alpha*scale-.62926938134296122) < 1e-12);
    CHECK(std::abs(r.beta*scale+.07693414130359175) < 1e-12);
  }
  // At y = 2 +/- h and delta = 1, A - hypot(1,2) ~ h^2/(2*5^1.5).
  constexpr double h0 = 0x1p-25;
  const std::vector<double> close{2-h0,2+h0};
  const auto r = h::conditional_fit({close.data(),2},NAN,NAN,1,0);
  REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(std::abs(r.alpha*h0*h0 - 5*std::sqrt(5.)) < 1e-10);
  CHECK(std::abs(r.beta/r.alpha - 2/std::sqrt(5.)) < 1e-12);
  const std::vector<double> gap{-3,1};
  const auto m = h::conditional_fit({gap.data(),2},2,0,1e-40,NAN);
  REQUIRE(m.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(std::abs(m.mu + 1) < 1e-12);
}
