#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/sinexp/mle.hpp"
#include "cppunivariate/distributions/sinexp/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("sinexp: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("sinexp",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dsinexp(x,p[0],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::psinexp(x,p[0],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qsinexp(x,p[0],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rsinexp(rng,p[0]);},1e-10);
}

TEST_CASE("sinexp: finite nonattainment on distinct original observations") {
  namespace c=cppunivariate;
  for (const std::vector<double> v: {std::vector<double>{.25,.3,1.7},
      {0,std::numeric_limits<double>::denorm_min()},{900,900,901},{1,std::nextafter(1.,2.)}}) {
    const auto x=mltest::as_span(v);
    const auto f=c::sinexp_mle(x);
    REQUIRE(f.status==c::SinexpStatus::Unattained);
    CHECK(c::outcome(f).kind==c::OutcomeKind::Nonexistence);
    CHECK(c::outcome(f).reason==c::OutcomeReason::Unattained);
    CHECK(c::outcome(f).certified);
    CHECK(f.stop_detail.limit_model==c::StopModel::None);
    CHECK(f.stop_detail.loglik_upper==doctest::Approx(v.size()*std::log(2.)-
        std::accumulate(v.begin(),v.end(),0.)).epsilon(1e-13));
    for (double p:{0.,.5,3.,100.,1e15}) {
      const auto held=c::sinexp_mle(x,p);
      CHECK(held.status==c::SinexpStatus::Ok);
      CHECK(held.logLik<=f.stop_detail.loglik_upper+1e-12);
    }
  }
  const std::vector<double> v{-.2};
  CHECK(c::sinexp_mle(mltest::as_span(v)).status==c::SinexpStatus::InvalidInput);
  CHECK(c::sinexp_mle(mltest::as_span(v),-1).status==c::SinexpStatus::InvalidArgument);
}

TEST_CASE("sinexp: all maximizing frequencies form a progression") {
  namespace c=cppunivariate;
  for (double a:{0.,.25,std::log(2.),std::nextafter(std::log(2.),1.),1.,900.}) {
    const std::vector<double> v(3,a);
    const auto r=c::sinexp_mle(mltest::as_span(v));
    REQUIRE(r.status==c::SinexpStatus::Ok);
    CHECK_FALSE(c::outcome(r).unique);
    CHECK(c::outcome(r).certified);
    REQUIRE(r.maximizers.size==1);
    const auto p=std::get<c::Progression>(r.maximizers.pieces[0].value);
    CHECK(r.freq==p.first);
    for (int k=0;k<5;++k) {
      const double t=cppunivariate::libm::fma(k,p.spacing,p.first);
      CHECK(r.maximizers.contains({{t}}));
      CHECK(std::abs(c::distributions::dsinexp(a,t,true)-(std::log(2.)-a))<1e-12);
    }
  }
}

TEST_CASE("sinexp: reduction, cubic tails and large-frequency phase") {
  namespace d=cppunivariate::distributions;
  for (double a:{.1,1.,1000.}) {
    CHECK(d::dsinexp(a,0,true)==d::dexp(a,1,true));
    CHECK(d::psinexp(a,0,false,true)==d::pexp(a,1,false,true));
    CHECK(d::qsinexp(-a,0,false,true)==d::qexp(-a,1,false,true));
  }
  CHECK(d::qsinexp(-800,3,true,true)==0);
  CHECK(d::qsinexp(-800,1.5,true,true)>0);
  CHECK(d::qsinexp(-3000,1.5,true,true)==0);
  CHECK(d::dsinexp(0,1.5,true)==-INFINITY);
  CHECK(d::dsinexp(0,.5,false)==2);
  CHECK(d::psinexp(1000,.5,false,true)==doctest::Approx(-3000+std::log(cppunivariate::pi*cppunivariate::pi/6)).epsilon(1e-14));
  CHECK(d::psinexp(1e-180,1.5,true,true)==doctest::Approx(3*std::log(1e-180)+std::log(1.5*cppunivariate::pi*cppunivariate::pi)).epsilon(1e-14));
  // 410-digit references from the direct log density at binary64 inputs.
  CHECK(std::abs(d::dsinexp(.37,1e308,true)-.3140441470369262)<1e-13);
  CHECK(std::abs(d::dsinexp(.15,1e55,true)-.5406891121029793)<1e-13);
  CHECK(std::abs(d::dsinexp(std::log(2.),1e16,true)+.18284861737804617)<1e-13);
  CHECK(std::isnan(d::qsinexp(1.1,1,true,false)));
}

TEST_CASE("sinexp: held golden and free outcome") {
  const auto g=mltest::load_distribution_golden("sinexp");
  const auto x=mltest::as_span(g.data);
  CHECK(cppunivariate::sinexp_mle(x).status==cppunivariate::SinexpStatus::Unattained);
  const auto f=cppunivariate::sinexp_mle(x,g.estimates.at("freq"));
  CHECK(f.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_sinexp));
}
