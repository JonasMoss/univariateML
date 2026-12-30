#include "test_support.hpp"
#include "cppunivariate/distributions/zipfmand/mle.hpp"
#include <vector>

TEST_CASE("zipfmand: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("zipfmand",
    [](double x, const std::vector<double>& p, bool log) {
      return cppunivariate::distributions::dzipfmand(x,p[0],p[1],p[2],log);
    },
    [](double x, const std::vector<double>& p, bool lower, bool log) {
      return cppunivariate::distributions::pzipfmand(x,p[0],p[1],p[2],lower,log);
    },
    [](double x, const std::vector<double>& p, bool lower, bool log) {
      return cppunivariate::distributions::qzipfmand(x,p[0],p[1],p[2],lower,log);
    },
    [](cppunivariate::distributions::StdRng<>& rng, const std::vector<double>& p) {
      return cppunivariate::distributions::rzipfmand(rng,p[0],p[1],p[2]);
    });
}

TEST_CASE("zipfmand: joint and conditional goldens") {
  const auto g=mltest::load_distribution_golden("zipfmand");
  std::vector<int> x(g.data.begin(),g.data.end());
  const double s=g.estimates.at("s"), v=g.estimates.at("v"), top=g.estimates.at("N");
  for (int mask=0; mask<8; ++mask) {
    const auto fit=cppunivariate::zipfmand_mle({x.data(),x.size()},mask&4 ? top : NAN,
        1e-10,200,mask&1 ? s : NAN,mask&2 ? v : NAN);
    REQUIRE(fit.status==cppunivariate::ZipfmandStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified==bool(mask&2));
    CHECK(fit.N==top);
    CHECK(fit.s==doctest::Approx(s).epsilon(mltest::kGolden_zipfmand));
    CHECK(fit.v==doctest::Approx(v).epsilon(mltest::kGolden_zipfmand));
    CHECK(fit.logLik==doctest::Approx(g.logLik).epsilon(1e-12));
  }
}

TEST_CASE("zipfmand: known and estimated endpoints, flat directions and escapes") {
  std::vector<int> x{1,2,3};
  const cppunivariate::ispan data{x.data(),x.size()};
  const auto flat=cppunivariate::zipfmand_mle(data,NAN);
  REQUIRE(flat.status==cppunivariate::ZipfmandStatus::Ok);
  REQUIRE(flat.maximizers.size==1);
  CHECK_FALSE(cppunivariate::outcome(flat).unique);
  CHECK(flat.N==3);
  CHECK(flat.s==0);
  CHECK(cppunivariate::zipfmand_mle(data,2).status==cppunivariate::ZipfmandStatus::InvalidInput);
  CHECK(cppunivariate::zipfmand_mle(data,5,1e-10,1).status==cppunivariate::ZipfmandStatus::Budget);
  x[2]=1;
  const auto pair=cppunivariate::zipfmand_mle(data,2);
  REQUIRE(pair.status==cppunivariate::ZipfmandStatus::Ok);
  REQUIRE(pair.maximizers.size==1);
  CHECK(pair.certified);
  CHECK_FALSE(cppunivariate::outcome(pair).unique);
  CHECK(pair.maximizers.contains({{2,1,0}}));
  CHECK_FALSE(pair.maximizers.contains({{2,1,1}}));
  const double exponent=std::log(2.)/std::log(1.5);
  CHECK(pair.maximizers.contains({{2,exponent,1}}));
  auto subset=pair.maximizers;
  REQUIRE(subset.slice({std::nullopt,exponent,std::nullopt})==cppunivariate::MaxsetStatus::Ok);
  CHECK(subset.contains({{2,exponent,1}}));
  x[2]=2;
  const auto reverse=cppunivariate::zipfmand_mle(data,NAN);
  REQUIRE(reverse.maximizers.size==1);
  CHECK(reverse.maximizers.contains({{2,-1,0}}));
  CHECK(reverse.maximizers.contains({{2,-exponent,1}}));
  x[2]=1;
  const auto exact=cppunivariate::zipfmand_mle(data,2,1e-10,200,1);
  REQUIRE(exact.status==cppunivariate::ZipfmandStatus::Ok);
  CHECK(exact.v==doctest::Approx(0.));
  x[1]=1;
  CHECK(cppunivariate::zipfmand_mle(data,2).status==cppunivariate::ZipfmandStatus::PointMass);
  CHECK(cppunivariate::zipfmand_mle(data,1).maximizers.size==1);
  CHECK(std::isnan(cppunivariate::distributions::dzipfmand(1,2,1,-1)));
}

TEST_CASE("zipfmand: block sums agree with an exact polynomial moment") {
  const double n=2147483647., den=n*(n+1)*(2*n+1)/6;
  const double upper=cppunivariate::distributions::pzipfmand(1,n,-2,0,false,true);
  CHECK(upper==doctest::Approx(std::log1p(-1/den)).scale(0).epsilon(1e-12));
  CHECK(cppunivariate::distributions::dzipfmand(n,n,-2,0)==doctest::Approx(n*n/den).scale(0).epsilon(1e-12));
}
