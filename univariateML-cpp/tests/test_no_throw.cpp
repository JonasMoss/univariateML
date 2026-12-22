#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"
#include "cppunivariate/special/special.hpp"
#include <cerrno>
#include <cmath>
#include <limits>

TEST_CASE("special-function errors return nonfinite values") {
#define CHECK_NONFINITE(expression) \
  do { \
    double result = 0.0; \
    CHECK_NOTHROW(result = (expression)); \
    CHECK_FALSE(std::isfinite(result)); \
  } while (false)
  CHECK_NONFINITE(cppunivariate::special::digamma(0.0));
  CHECK_NONFINITE(cppunivariate::special::digamma(-1.0));
  CHECK_NONFINITE(cppunivariate::special::trigamma(0.0));
  CHECK_NONFINITE(cppunivariate::special::tetragamma(0.0));
  CHECK_NONFINITE(cppunivariate::special::psigamma(-1.0, 3));
  CHECK_NONFINITE(cppunivariate::special::lbeta(-0.5, 2.0));
  CHECK_NONFINITE(cppunivariate::special::lgamma(std::numeric_limits<double>::max()));
}

TEST_CASE("distribution errors return NaN without exceptions") {
#define CHECK_NAN(expression) \
  do { \
    double result = 0.0; \
    CHECK_NOTHROW(result = (expression)); \
    CHECK(std::isnan(result)); \
  } while (false)
  CHECK_NAN(cppunivariate::special::pnorm(0, 0, -1, true, false));
  CHECK_NAN(cppunivariate::special::qnorm(0.5, 0, -1, true, false));
  CHECK_NAN(cppunivariate::special::plogis(0, 0, -1, true, false));
  CHECK_NAN(cppunivariate::special::qlogis(2, 0, 1, true, false));
  CHECK_NAN(cppunivariate::special::pgamma(1, -1, 1, true, false));
  CHECK_NAN(cppunivariate::special::qgamma(-0.1, 1, 1, true, false));
  CHECK_NAN(cppunivariate::special::pt(1, -1, true, false));
  CHECK_NAN(cppunivariate::special::qt(1.1, 2, false, false));
  CHECK_NAN(cppunivariate::special::beta_cdf(0.5, -1, 2, true));
  CHECK_NAN(cppunivariate::special::beta_quantile(2, 1, 2, true));
  CHECK_NAN(cppunivariate::special::binomial_cdf(1, -1, 0.5, true));
  CHECK_NAN(cppunivariate::special::binomial_quantile(-1, 10, 0.5, true));
  CHECK_NAN(cppunivariate::special::poisson_cdf(1, -1, true));
  CHECK_NAN(cppunivariate::special::poisson_quantile(2, 1, true));
  CHECK_NAN(cppunivariate::special::negative_binomial_cdf(1, -1, 0.5, true));
  CHECK_NAN(cppunivariate::special::negative_binomial_quantile(2, 1, 0.5, true));
  CHECK_NAN(cppunivariate::special::inverse_gaussian_cdf(1, -1, 1, true));
  CHECK_NAN(cppunivariate::special::inverse_gaussian_quantile(2, 1, 1, true));
}

TEST_CASE("an exhausted series or root search returns NaN, not its last value") {
  using cppunivariate::special::checked;
  using cppunivariate::special::NoThrowPolicy;
  namespace bmp = boost::math::policies;
  // Force the cap at ordinary arguments, where the full budget converges.
  typedef bmp::normalise<NoThrowPolicy,bmp::max_series_iterations<3>>::type Short;
  double forced = 0, full = 0;
  CHECK_NOTHROW(forced = checked([]{ return boost::math::gamma_p(30.0,28.0,Short{}); }));
  CHECK_NOTHROW(full = checked([]{ return boost::math::gamma_p(30.0,28.0,NoThrowPolicy{}); }));
  CHECK(std::isnan(forced));
  CHECK(full == doctest::Approx(0.37738969431439764).epsilon(1e-13));
  // The value alone gives no sign of the failure.
  const double silent = boost::math::gamma_p(30.0,28.0,Short{});
  CHECK(std::isfinite(silent));
  CHECK(std::abs(silent-full) > 1e-6);
  // Real caps: P(a,a) and its noncentral analogue are 1/2 to 1e-6 here, but
  // the capped sums gave 0.96 and 0.62. The gamma tail has another route:
  // P(a,a) = 1/2 + 1/(3 sqrt(2 pi a)) + O(a^(-3/2)).
  CHECK(cppunivariate::special::gamma_p(1e14,1e14) == doctest::Approx(.5+1.3298076013381091e-8).epsilon(1e-12));
  // Poisson: P(X<=m) = 1/2 + 2/(3 sqrt(2 pi m)) + O(m^(-3/2)).
  CHECK(cppunivariate::special::poisson_cdf(1e14,1e14,true) == doctest::Approx(.5+2.6596152026762182e-8).epsilon(1e-12));
  CHECK(cppunivariate::special::poisson_cdf(1e308,1e308,false) == doctest::Approx(.5).epsilon(1e-14));
  CHECK(cppunivariate::special::gamma_q(1e14,1e14) == doctest::Approx(.5-1.3298076013381091e-8).epsilon(1e-12));
  CHECK_NAN(cppunivariate::special::pnchisq(2e12,2,2e12,true));
  // The inverse stopped elsewhere or threw.
  CHECK_NAN(cppunivariate::special::ibeta_inv(4,2,1e-120));
  CHECK_NAN(cppunivariate::special::ibeta_inv(6,2,1e-250));
  CHECK_NAN(cppunivariate::special::ibetac_inv(4,2,1e-120));
}

TEST_CASE("backend calls leave errno alone") {
  for (int before : {0,EDOM,ERANGE}) {
    errno = before;
    CHECK(cppunivariate::special::gamma_p(2,1) > 0);
    CHECK(errno == before);
    CHECK(std::isnan(cppunivariate::special::pnchisq(2e12,2,2e12,true)));
    CHECK(errno == before);
  }
  errno = 0;
}

TEST_CASE("two large beta shapes do not reach the backend fraction") {
  using namespace cppunivariate::special;
  // It returned 0.007 at 1e20 with extended and 125 with double arithmetic.
  for (double a : {1e5,1e8,1e12,1e16,1e20,1e200}) {
    CHECK(ibeta(a,a,.5) == doctest::Approx(.5).epsilon(1e-14));
    CHECK(ibetac(a,a,.5) == doctest::Approx(.5).epsilon(1e-14));
    CHECK(beta_cdf(.5,a,a,true) == doctest::Approx(.5).epsilon(1e-14));
    CHECK(binomial_cdf(a,2*a,.5,false) == doctest::Approx(.5-.28209479177387814/std::sqrt(a)).epsilon(1e-8));
    CHECK(negative_binomial_cdf(a-1,a,.5,true) == doctest::Approx(.5).epsilon(1e-14));
  }
  // An overwhelming tail is zero, not NaN.
  CHECK(negative_binomial_cdf(1e300,1e8,.5,false) == 0);
  CHECK(negative_binomial_cdf(1e300,1e8,.5,true) == 1);
}

TEST_CASE("logs of backend tails below the normal range") {
  using namespace cppunivariate::special;
  // log Q(38.4) and log Q(40), 50-digit erfc.
  CHECK(pnorm(38.4,0,1,false,true) == doctest::Approx(-741.84767301524831).epsilon(1e-13));
  CHECK(pnorm(-40,0,1,true,true) == doctest::Approx(-804.60844201375379).epsilon(1e-13));
  CHECK(pnorm(-std::numeric_limits<double>::infinity(),0,1,true,true) == -std::numeric_limits<double>::infinity());
  CHECK_NAN(pgamma(740,1,1,false,true));
  CHECK_NAN(pt(1e40,9,false,true));
}

TEST_CASE("overflow and endpoint errors return infinity") {
  CHECK_NONFINITE(cppunivariate::special::qnorm(1, 0, 1, true, false));
  CHECK_NONFINITE(cppunivariate::special::qgamma(1, 1, 1, true, false));
  CHECK_NONFINITE(cppunivariate::special::qnorm(0.99, 0,
      std::numeric_limits<double>::max(), true, false));
}
#undef CHECK_NAN
#undef CHECK_NONFINITE

#include <type_traits>
#ifdef BOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS
static_assert(std::is_same<CPPUNIV_EXTENDED_REAL,double>::value, "double-width seam");
static_assert(std::is_same<cppunivariate::ExtendedReal,double>::value, "Boost seam agrees");
#else
static_assert(std::is_same<CPPUNIV_EXTENDED_REAL,long double>::value, "native seam");
static_assert(std::is_same<cppunivariate::ExtendedReal,long double>::value, "Boost seam agrees");
#endif

TEST_CASE("discrete backend quantiles: CDF failures never enter Boost rounding") {
  CHECK(std::isnan(cppunivariate::special::discrete_cdf_quantile(.5,10,true,
      [](double,bool){return NAN;})));
  CHECK(cppunivariate::special::binomial_quantile(.5,10,.5,true)==5);
  CHECK(cppunivariate::special::poisson_quantile(.5,1,true)==1);
  CHECK(cppunivariate::special::poisson_quantile(.5,0,true)==0);
  CHECK(cppunivariate::special::negative_binomial_quantile(.5,0,.5,true)==0);
  CHECK(cppunivariate::special::negative_binomial_quantile(.5,1,.5,true)==0);
}
