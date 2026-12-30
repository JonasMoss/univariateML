#include "test_support.hpp"
#include "cppunivariate/distributions/poilog/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <vector>
#include <cmath>

TEST_CASE("poilog: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("poilog",
    [](double x,const std::vector<double>& p,bool l) {
      return cppunivariate::distributions::dpoilog(x,p[0],p[1],l);
    },
    [](double x,const std::vector<double>& p,bool t,bool l) {
      return cppunivariate::distributions::ppoilog(x,p[0],p[1],t,l);
    },
    [](double x,const std::vector<double>& p,bool t,bool l) {
      return cppunivariate::distributions::qpoilog(x,p[0],p[1],t,l);
    },
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p) {
      return cppunivariate::distributions::rpoilog(rng,p[0],p[1]);
    });
}

TEST_CASE("poilog: golden, holds and the Poisson member") {
  const auto g=mltest::load_distribution_golden("poilog");
  const auto m=g.estimates.at("meanlog"), s=g.estimates.at("sdlog");
  std::vector<int> data(g.data.begin(),g.data.end());
  for (int mask=0;mask<4;++mask) {
    CAPTURE(mask);
    const auto r=cppunivariate::poilog_mle({data.data(),data.size()},mask&1?m:NAN,mask&2?s:NAN);
    REQUIRE(r.status==cppunivariate::PoilogStatus::Ok);
    CHECK(r.meanlog==doctest::Approx(m).epsilon(1e-10));
    CHECK(r.sdlog==doctest::Approx(s).epsilon(1e-10));
    CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(1e-12));
    CHECK(cppunivariate::outcome(r).certified==bool(mask&2));
    if (mask&1) CHECK(r.meanlog==m);
    if (mask&2) CHECK(r.sdlog==s);
  }
  for (int x : {0,1,10,1000}) {
    namespace d=cppunivariate::distributions;
    CHECK(d::dpoilog(x,m,0,true)==d::dpois(x,std::exp(m),true));
    CHECK(d::ppoilog(x,m,0,false,true)==d::ppois(x,std::exp(m),false,true));
  }
}
TEST_CASE("poilog: profile, unattained zero data, invalid holds and budget") {
  const std::vector<int> v{0,0,0,1,1,2,3,3,5,9,14},z{0,0},a{1,2,1,2};
  const cppunivariate::ispan x{v.data(),v.size()}, zeros{z.data(),z.size()};
  const auto r=cppunivariate::poilog_mle(x);
  REQUIRE(r.status==cppunivariate::PoilogStatus::Ok);
  CHECK(r.meanlog==doctest::Approx(.62675286302732).epsilon(1e-10));
  CHECK(r.sdlog==doctest::Approx(1.17336530010263).epsilon(1e-10));
  CHECK_FALSE(cppunivariate::outcome(r).certified);
  CHECK(cppunivariate::poilog_mle(x,NAN,-1).status==cppunivariate::PoilogStatus::InvalidArgument);
  CHECK(cppunivariate::poilog_mle(x,NAN,NAN,1e-10,1).status==cppunivariate::PoilogStatus::IterationFailure);
  CHECK(cppunivariate::poilog_mle(zeros).status==cppunivariate::PoilogStatus::ZeroLimit);
  CHECK(cppunivariate::poilog_mle(zeros,0).status==cppunivariate::PoilogStatus::Unattained);
  CHECK(cppunivariate::poilog_mle(zeros,-1).sdlog==0);
  const auto f=cppunivariate::poilog_mle({a.data(),a.size()});
  CHECK(f.sdlog==0);
  CHECK(f.certified);
}
TEST_CASE("poilog: direct upper tail beyond binary64 probability") {
  namespace d=cppunivariate::distributions;
  CHECK(d::dpoilog(1,-740,0,true)==-740);
  CHECK(d::ppoilog(0,-1000,0,false,true)==-1000);
  CHECK(d::qpoilog(-1200,-1000,0,false,true)==1);
  CHECK(d::ppoilog(10,1000,0,true,true)==-INFINITY);
  CHECK(std::isfinite(d::dpoilog(1e308,710,0,true)));
  CHECK(d::qpoilog(.5,1000,0,true,false)==INFINITY);
  for (double lp:{-30.,-800.,-10000.}) {
    const double q=d::qpoilog(lp,.5,.9,false,true);
    REQUIRE(std::isfinite(q));
    const auto cdf=[](double x){return d::ppoilog(x,.5,.9,false,true);};
    CHECK(cdf(q)<=lp+std::abs(lp)*2e-14);
    if (lp>-100) CHECK(cdf(q-1)>lp);
  }
}
