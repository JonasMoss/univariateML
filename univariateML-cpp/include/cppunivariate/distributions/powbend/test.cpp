#include "test_support.hpp"
#include "cppunivariate/distributions/powbend/mle.hpp"
#include <vector>

TEST_CASE("powbend: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("powbend",
    [](double x, const std::vector<double>& p, bool log) {
      return cppunivariate::distributions::dpowbend(x,p[0],p[1],log);
    },
    [](double x, const std::vector<double>& p, bool lower, bool log) {
      return cppunivariate::distributions::ppowbend(x,p[0],p[1],lower,log);
    },
    [](double x, const std::vector<double>& p, bool lower, bool log) {
      return cppunivariate::distributions::qpowbend(x,p[0],p[1],lower,log);
    },
    [](cppunivariate::distributions::StdRng<>& rng, const std::vector<double>& p) {
      return cppunivariate::distributions::rpowbend(rng,p[0],p[1]);
    });
}

TEST_CASE("powbend: joint and conditional goldens") {
  const auto golden=mltest::load_distribution_golden("powbend");
  std::vector<int> x(golden.data.begin(),golden.data.end());
  const double s=golden.estimates.at("s"), w=golden.estimates.at("omega");
  for (int mask=0; mask<4; ++mask) {
    const auto fit=cppunivariate::powbend_mle({x.data(),x.size()},1e-10,200,
                                             mask&1 ? s : NAN,mask&2 ? w : NAN);
    REQUIRE(fit.status==cppunivariate::PowbendStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(fit.s==doctest::Approx(s).epsilon(mltest::kGolden_powbend));
    CHECK(fit.omega==doctest::Approx(w).epsilon(mltest::kGolden_powbend));
    CHECK(fit.logLik==doctest::Approx(golden.logLik).epsilon(1e-12));
  }
}

TEST_CASE("powbend: exposed faces and conditional fits") {
  std::vector<int> x{3,4,3,4};
  const cppunivariate::ispan sample{x.data(),x.size()};
  const auto adj=cppunivariate::powbend_mle(sample);
  REQUIRE(adj.status==cppunivariate::PowbendStatus::AdjacentLimit);
  CHECK(adj.stop_detail.limit_model==cppunivariate::StopModel::TwoPoint);
  CHECK(adj.stop_detail.limit_loglik==doctest::Approx(-4*std::log(2.)));
  const auto geometric=cppunivariate::powbend_mle(sample,1e-10,200,0);
  REQUIRE(geometric.status==cppunivariate::PowbendStatus::Ok);
  CHECK(geometric.omega==doctest::Approx(std::log(3.5/2.5)));
  CHECK(cppunivariate::powbend_mle(sample,1e-10,200,NAN,.1).status==cppunivariate::PowbendStatus::Ok);
  std::fill(x.begin(),x.end(),3);
  CHECK(cppunivariate::powbend_mle(sample).status==cppunivariate::PowbendStatus::PointMass);
  std::fill(x.begin(),x.end(),1);
  CHECK(cppunivariate::powbend_mle(sample,1e-10,200,2).status==cppunivariate::PowbendStatus::PointMass);
  CHECK(cppunivariate::powbend_mle(sample,1e-10,200,2,0).status==cppunivariate::PowbendStatus::Ok);
  x[0]=0;
  CHECK(cppunivariate::powbend_mle(sample).status==cppunivariate::PowbendStatus::InvalidInput);
  CHECK(std::isnan(cppunivariate::distributions::dpowbend(2,1,0)));
}

TEST_CASE("powbend: attained zeta boundary and a negative interior exponent") {
  std::vector<int> x(40,1);
  x.insert(x.end(),{2,2,2,2,2,2,3,3,60});
  const auto z=cppunivariate::powbend_mle({x.data(),x.size()});
  REQUIRE(z.status==cppunivariate::PowbendStatus::Ok);
  CHECK(z.omega==0);
  CHECK(z.s==doctest::Approx(cppunivariate::zeta_mle({x.data(),x.size()}).s).epsilon(1e-9));
  x.assign(20,1); x.insert(x.end(),10,2); x.insert(x.end(),6,3);
  x.insert(x.end(),{4,4,4,5,5,7});
  const auto r=cppunivariate::powbend_mle({x.data(),x.size()});
  REQUIRE(r.status==cppunivariate::PowbendStatus::Ok);
  CHECK(r.s==doctest::Approx(-.25031623383905544).epsilon(1e-10));
  CHECK(r.omega==doctest::Approx(.75420198046268161).epsilon(1e-10));
  CHECK(cppunivariate::powbend_mle({x.data(),x.size()},1e-10,1).status==cppunivariate::PowbendStatus::Budget);
}

TEST_CASE("powbend: concentrated counts far from the origin") {
  // Independent 80-decimal score roots, summing ordinary powers times
  // exponential cutoffs at ranks b-50 through b+50 around each mean b.
  const auto check=[](int b, double s, double w) {
    const int x[]={b-1,b,b+1};
    const auto fit=cppunivariate::powbend_mle({x,3});
    REQUIRE(fit.status==cppunivariate::PowbendStatus::Ok);
    CHECK(fit.s==doctest::Approx(s).epsilon(1e-10));
    CHECK(fit.omega==doctest::Approx(w).epsilon(1e-10));
  };
  check(1001,-1502847.698143093,1501.3473515791394);
  check(2147483646,-6.916828162618145e18,3220899109.290886);
}
