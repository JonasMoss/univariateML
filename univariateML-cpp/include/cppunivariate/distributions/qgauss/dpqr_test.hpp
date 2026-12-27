#include "test_support.hpp"
#include "cppunivariate/distributions/qgauss/dpqr.hpp"

TEST_CASE("qgauss: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("qgauss",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dqgauss(x,p[0],p[1],p[2],log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pqgauss(x,p[0],p[1],p[2],lower,log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qqgauss(x,p[0],p[1],p[2],lower,log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rqgauss(rng,p[0],p[1],p[2]); });
}

TEST_CASE("qgauss: endpoint density depends on the bounded shape") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-4.,-1.,-.25}) {
    const double h = 2/std::sqrt(-eta);
    for (int side : {-1,1}) {
      const double edge = 1+side*h;
      CHECK(d::dqgauss(edge,1,2,eta,false) == (eta < -1 ? INFINITY : eta == -1 ? .25 : 0));
      CHECK(d::dqgauss(std::nextafter(edge,side*INFINITY),1,2,eta,true) == -INFINITY);
      CHECK(std::isfinite(d::dqgauss(std::nextafter(edge,1.),1,2,eta,true)));
      CHECK(d::pqgauss(edge,1,2,eta,side<0,true) == -INFINITY);
      CHECK(d::qqgauss(-INFINITY,1,2,eta,side<0,true) == edge);
    }
  }
}

TEST_CASE("qgauss: continuous normal limit and symmetric log tails") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-1e-20,0.,1e-20}) {
    CHECK(d::dqgauss(3,1,2,eta,true) == doctest::Approx(d::dnorm(3,1,2,true)).epsilon(1e-14));
    CHECK(d::pqgauss(21,1,2,eta,false,true) == doctest::Approx(d::pnorm(21,1,2,false,true)).epsilon(1e-14));
  }
  for (double eta : {-1e-9,-1e-14,0.,1e-14,1e-9,.25}) {
    CAPTURE(eta);
    CHECK(d::qqgauss(.5,1,2,eta,true,false) == 1.);
    for (double lp : {-10.,-100.,-800.}) {
      const double r = d::qqgauss(lp,0,1,eta,false,true);
      CHECK(d::qqgauss(lp,0,1,eta,true,true) == -r);
      CHECK(d::pqgauss(r,0,1,eta,false,true) == doctest::Approx(lp).epsilon(1e-11));
    }
  }
}

TEST_CASE("qgauss: small quantiles near a zero support endpoint") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-4.,-1.,-.25}) {
    const double mu = 1/std::sqrt(-eta);
    for (double lp : {-30.,-100.,-300.}) {
      const double q = d::qqgauss(lp,mu,1,eta,true,true);
      CHECK(q > 0);
      CHECK(d::pqgauss(q,mu,1,eta,true,true) == doctest::Approx(lp).epsilon(1e-11));
    }
  }
}

TEST_CASE("qgauss: invalid parameters and probabilities") {
  namespace d = cppunivariate::distributions;
  cppunivariate::distributions::StdRng<> rng(91);
  CHECK(std::isnan(d::dqgauss(0,0,0,-1,false)));
  CHECK(std::isnan(d::pqgauss(0,0,1,INFINITY,false,true)));
  CHECK(std::isnan(d::qqgauss(1.1,0,1,-.25,true,false)));
  CHECK(std::isnan(d::qqgauss(.1,0,1,-.25,true,true)));
  CHECK(std::isnan(d::rqgauss(rng,NAN,1,-1)));
}
