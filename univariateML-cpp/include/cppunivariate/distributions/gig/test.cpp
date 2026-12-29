#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/gig/mle.hpp"
#include "cppunivariate/distributions/gig/dpqr.hpp"
#include "cppunivariate/distributions/invgauss/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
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

TEST_CASE("gig: wide log-scale quantiles and their reciprocals") {
  // Independent upper incomplete gamma bounds, see the dossier (#156).
  const double p=1.6427283930225955e-7;
  for (const auto& row : std::array<std::array<double,2>,4>{{
      {9.260541887984375e-61,5.9124808516581127588e-62},
      {1e-120,6.93163278922356582e-122},
      {1e-215,7.4661540118938455691e-217},
      {1e-295,7.7900339794139630321e-297}}}) {
    const double z=row[0];
    CAPTURE(z);
    for (bool logp : {false,true}) {
      const double prob=logp ? std::log(p) : p;
      const double x=cppunivariate::distributions::qgig(prob,-z,z,z,true,logp);
      const double y=cppunivariate::distributions::qgig(prob,z,z,z,false,logp);
      CHECK(std::abs(x/row[1]-1)<1e-11);
      CHECK(std::abs(y*row[1]-1)<1e-11);
    }
  }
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

TEST_CASE("gig: resolve the median and its neighbours under extreme concentration") {
  for (double z : {1e40,1e100,1e300}) {
    const auto l=cppunivariate::distributions::dgig(2,0,4*z,z,true);
    CHECK(l==doctest::Approx(.5*std::log(z/(4*std::acos(-1.)))).epsilon(1e-13));
    CHECK(cppunivariate::distributions::pgig(2,0,4*z,z,true,false)==.5);
    CHECK(cppunivariate::distributions::qgig(.5,0,4*z,z,true,false)==2.);
    CHECK(cppunivariate::distributions::pgig(std::nextafter(2.,1.),0,4*z,z,true,false)==0.);
    CHECK(cppunivariate::distributions::pgig(std::nextafter(2.,3.),0,4*z,z,true,false)==1.);
  }
}

TEST_CASE("gig: both faces, exact held equality, constants and failure reasons") {
  const std::vector<double> x{1.,3.,3.,3.}, y{1.,1./3,1./3,1./3}, one{1.,1.}, bad{0.,1.};
  const auto gx=cppunivariate::gig_mle(mltest::as_span(x));
  const auto gy=cppunivariate::gig_mle(mltest::as_span(y));
  REQUIRE(gx.status==cppunivariate::GigStatus::GammaLimit);
  REQUIRE(gy.status==cppunivariate::GigStatus::InvGammaLimit);
  CHECK(gx.stop_detail.limit_model==cppunivariate::StopModel::Gamma);
  CHECK(gy.stop_detail.limit_model==cppunivariate::StopModel::InvGamma);
  CHECK(gx.stop_detail.limit_coef[0]==doctest::Approx(5.576601328674918).epsilon(1e-12));
  CHECK(gy.stop_detail.limit_coef[0]==doctest::Approx(gx.stop_detail.limit_coef[0]).epsilon(1e-12));
  CHECK(gy.stop_detail.limit_coef[1]*gx.stop_detail.limit_coef[1]==doctest::Approx(1.).epsilon(1e-12));
  const auto v=mltest::as_span(one);
  CHECK(cppunivariate::gig_mle(v,2,NAN,2).status==cppunivariate::GigStatus::GammaLimit);
  CHECK(cppunivariate::gig_mle(v,-2,2,NAN).status==cppunivariate::GigStatus::InvGammaLimit);
  for (int mask=0; mask<8; ++mask) {
    const auto fit=cppunivariate::gig_mle(v,mask&1 ? .5 : NAN,mask&2 ? 1. : NAN,mask&4 ? 1. : NAN);
    const bool unbounded=mask==0 || mask==1 || mask==2 || mask==4;
    CHECK(fit.status==(unbounded ? cppunivariate::GigStatus::Unbounded : cppunivariate::GigStatus::Ok));
  }
  CHECK(cppunivariate::gig_mle(mltest::as_span(bad)).status==cppunivariate::GigStatus::InvalidInput);
  CHECK(cppunivariate::gig_mle(v,NAN,-1,1).status==cppunivariate::GigStatus::InvalidArgument);
  CHECK(cppunivariate::gig_mle(mltest::as_span(x),NAN,NAN,NAN,1e-10,1).status==
        cppunivariate::GigStatus::IterationFailure);
  CHECK(cppunivariate::outcome(cppunivariate::gig_mle(v,NAN,1,1,1e-16)).reason==
        cppunivariate::OutcomeReason::Tolerance);
}

TEST_CASE("gig: independent draws obey the log-scale score identity") {
  // Integration by parts gives E[psi*X - chi/X] = 2*lambda and
  // Var(psi*X - chi/X) = 2*E[psi*X + chi/X].
  cppunivariate::distributions::StdRng<> rng(144);
  for (const auto& p : std::array<std::array<double,3>,5>{{
      {{0.,500.,500.}},{{2.75,.1,2.}},{{-2.75,2.,.1}},{{2.,1e-9,2.}},{{-2.,2.,1e-9}}}}) {
    CAPTURE(p[0]);
    CAPTURE(p[1]);
    CAPTURE(p[2]);
    double score=0, variance=0, squares=0;
    for (int i=0; i<20000; ++i) {
      const double x=cppunivariate::distributions::rgig(rng,p[0],p[1],p[2]);
      const double residual=p[2]*x-p[1]/x-2*p[0];
      score+=residual;
      squares+=residual*residual;
      variance+=2*(p[2]*x+p[1]/x);
    }
    CHECK(std::abs(score)<5*std::sqrt(variance));
    CHECK(std::abs(squares/variance-1)<.06);
  }
}
