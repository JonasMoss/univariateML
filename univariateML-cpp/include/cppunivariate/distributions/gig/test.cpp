#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/gig/mle.hpp"
#include "cppunivariate/distributions/gig/dpqr.hpp"
#include "cppunivariate/distributions/invgauss/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>

TEST_CASE("gig: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("gig",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dgig(x,p[0],p[1],p[2],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::pgig(x,p[0],p[1],p[2],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qgig(x,p[0],p[1],p[2],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rgig(rng,p[0],p[1],p[2]);},1e-10);
}

TEST_CASE("gig: inverse Gaussian special case and reciprocal symmetry") {
  for (double x : {.01,.25,1.,3.,40.}) {
    CAPTURE(x);
    CHECK(cppunivariate::distributions::dgig(x,-.5,2.,.5,true)==
          doctest::Approx(cppunivariate::distributions::dinvgauss(x,2.,2.,true)).epsilon(1e-12));
    for (bool lower : {false,true}) {
      CHECK(cppunivariate::distributions::pgig(x,-.5,2.,.5,lower,true)==
            doctest::Approx(cppunivariate::distributions::pinvgauss(x,2.,2.,lower,true)).epsilon(1e-11));
      CHECK(cppunivariate::distributions::pgig(x,1.2,2.,.1,lower,true)==
            doctest::Approx(cppunivariate::distributions::pgig(1/x,-1.2,.1,2.,!lower,true)).epsilon(1e-12));
    }
  }
  for (double z : {1e-60, .1, 1., 500., 1e8}) {
    CHECK(cppunivariate::distributions::pgig(1.,0.,z,z,true,false)==doctest::Approx(.5).epsilon(1e-13));
    CHECK(cppunivariate::distributions::qgig(.5,0.,z,z,true,false)==doctest::Approx(1.).epsilon(1e-13));
  }
  CHECK(std::isnan(cppunivariate::distributions::dgig(1.,INFINITY,1.,1.,false)));
  CHECK(std::isnan(cppunivariate::distributions::pgig(1.,.5,0.,1.,true,false)));
  CHECK(std::isnan(cppunivariate::distributions::qgig(.5,.5,1.,-1.,true,false)));
  CHECK(std::isnan(cppunivariate::distributions::qgig(2.,.5,1.,1.,true,false)));
}

TEST_CASE("gig: all eight hold patterns and independent golden") {
  const auto g=mltest::load_distribution_golden("gig");
  const auto x=mltest::as_span(g.data);
  for (int mask=0; mask<8; ++mask) {
    CAPTURE(mask);
    const auto fit=cppunivariate::gig_mle(x,mask&1 ? .5 : NAN,
                                           mask&2 ? 1. : NAN,mask&4 ? 1. : NAN);
    REQUIRE(fit.status==cppunivariate::GigStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(cppunivariate::outcome(fit).unique);
    if (mask&1) CHECK(fit.lambda==.5);
    if (mask&2) CHECK(fit.chi==1.);
    if (mask&4) CHECK(fit.psi==1.);
    const auto evaluated=cppunivariate::gig_mle(x,fit.lambda,fit.chi,fit.psi);
    CHECK(fit.logLik==evaluated.logLik);
    CHECK(evaluated.iterations==0);
    CHECK(fit.logLik<=g.logLik+1e-10);
    if (!mask) {
      CHECK(fit.lambda==doctest::Approx(g.estimates.at("lambda")).epsilon(mltest::kGolden_gig).scale(0));
      CHECK(fit.chi==doctest::Approx(g.estimates.at("chi")).epsilon(mltest::kGolden_gig).scale(0));
      CHECK(fit.psi==doctest::Approx(g.estimates.at("psi")).epsilon(mltest::kGolden_gig).scale(0));
      CHECK(fit.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_gig).scale(0));
    }
  }
}
