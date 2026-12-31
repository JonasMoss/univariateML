#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/ssqnorm/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>

TEST_CASE("ssqnorm: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("ssqnorm",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dssqnorm(x,p[0],p[1],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::pssqnorm(x,p[0],p[1],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qssqnorm(x,p[0],p[1],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rssqnorm(rng,p[0],p[1]);},1e-10);
}

TEST_CASE("ssqnorm: a pole is unbounded with every hold pattern") {
  namespace c = cppunivariate;
  for (const std::vector<double>& v : {std::vector<double>{1}, {1,1}, {-3,1,4}, {0,1,1,2}}) {
    const auto x = mltest::as_span(v);
    for (const auto& r : {c::ssqnorm_mle(x), c::ssqnorm_mle(x,NAN,2),
                          c::ssqnorm_mle(x,1), c::ssqnorm_mle(x,1,2)}) {
      CHECK(r.status == c::SsqnormStatus::Unbounded);
      CHECK(c::outcome(r).kind == c::OutcomeKind::Nonexistence);
      CHECK(c::outcome(r).reason == c::OutcomeReason::Unbounded);
      CHECK(c::outcome(r).certified);
    }
  }
  const std::vector<double> values{0,1}, bad{0,INFINITY}, empty;
  CHECK(c::ssqnorm_mle(mltest::as_span(bad),0).status == c::SsqnormStatus::InvalidInput);
  CHECK(c::ssqnorm_mle(mltest::as_span(empty)).status == c::SsqnormStatus::InvalidInput);
  CHECK(c::ssqnorm_mle(mltest::as_span(values),INFINITY).status == c::SsqnormStatus::InvalidArgument);
  CHECK(c::ssqnorm_mle(mltest::as_span(values),NAN,0).status == c::SsqnormStatus::InvalidArgument);
}

TEST_CASE("ssqnorm: conditional likelihood is maximized at the mean absolute distance") {
  namespace c = cppunivariate;
  const std::vector<double> v{-3,-1,0,5,9};
  const auto x = mltest::as_span(v);
  const auto r = c::ssqnorm_mle(x,2);
  REQUIRE(r.status == c::SsqnormStatus::Ok);
  CHECK(c::outcome(r).unique);
  CHECK(c::outcome(r).certified);
  CHECK(r.mu == 2);
  CHECK(r.sigma == 4);
  for (double scale : {.001, .5, 3.99, 4.01, 10., 1e7}) {
    const auto held = c::ssqnorm_mle(x,2,scale);
    CHECK(held.status == c::SsqnormStatus::Ok);
    CHECK(held.logLik < r.logLik);
  }
  const double tiny = std::numeric_limits<double>::denorm_min();
  const std::vector<double> very_small{tiny,3*tiny}, unrepresentable{tiny,2*tiny};
  CHECK(c::ssqnorm_mle(mltest::as_span(very_small),0).sigma == 2*tiny);
  CHECK(c::ssqnorm_mle(mltest::as_span(unrepresentable),0).status == c::SsqnormStatus::NumericalFailure);
  const double big = std::numeric_limits<double>::max();
  const std::vector<double> wide{big,0,0,0}, too_wide{big};
  const auto fit = c::ssqnorm_mle(mltest::as_span(wide),-big/2);
  CHECK(fit.sigma == doctest::Approx(.75*big));
  CHECK(std::isfinite(fit.logLik));
  CHECK(c::ssqnorm_mle(mltest::as_span(too_wide),-big).status == c::SsqnormStatus::NumericalFailure);
}

TEST_CASE("ssqnorm: median, extreme units, tail direction and deep log probabilities") {
  namespace d = cppunivariate::distributions;
  CHECK(d::dssqnorm(1,1,2,false) == INFINITY);
  CHECK(d::dssqnorm(1,1,2,true) == INFINITY);
  CHECK(d::pssqnorm(1,1,2,false,false) == .5);
  CHECK(d::qssqnorm(.5,1,2,false,false) == 1);
  CHECK(std::isnan(d::qssqnorm(1.2,0,1,true,false)));
  CHECK(std::isnan(d::pssqnorm(1,0,-1,true,false)));
  CHECK(d::qssqnorm(0,0,1,false,false) == INFINITY);
  const double big = std::numeric_limits<double>::max();
  CHECK(d::pssqnorm(big,-big,big,true,false) == doctest::Approx(d::pnorm(std::sqrt(2.),0,1,true,false)));
  CHECK(d::dssqnorm(big,0,.5,true) == -big);
  CHECK(d::pssqnorm(big,0,.5,false,true) == -big);
  CHECK(std::isfinite(d::dssqnorm(std::nextafter(1.,2.),1,1,true)));
  for (bool lower : {true,false}) {
    for (double lp : {-1.,-1000.,-1e4,-1e50,-1e308}) {
      const double q = d::qssqnorm(lp,0,.25,lower,true);
      CHECK(std::isfinite(q));
      CHECK(d::pssqnorm(q,0,.25,lower,true)/lp == doctest::Approx(1).epsilon(1e-13));
    }
  }
}

TEST_CASE("ssqnorm: golden sample with held location") {
  const auto g = mltest::load_distribution_golden("ssqnorm");
  const auto x = mltest::as_span(g.data);
  const auto r = cppunivariate::ssqnorm_mle(x,g.estimates.at("mu"));
  REQUIRE(r.status == cppunivariate::SsqnormStatus::Ok);
  CHECK(r.sigma == doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_ssqnorm));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_ssqnorm));
  CHECK(cppunivariate::ssqnorm_mle(x).status == cppunivariate::SsqnormStatus::Unbounded);
}
