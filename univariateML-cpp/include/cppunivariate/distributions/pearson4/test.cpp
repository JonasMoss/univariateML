#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/pearson4/mle.hpp"
#include "cppunivariate/distributions/pearson4/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("pearson4: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("pearson4",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dpearson4(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::ppearson4(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qpearson4(x,p[0],p[1],p[2],p[3],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rpearson4(rng,p[0],p[1],p[2],p[3]);},1e-10);
}

TEST_CASE("pearson4: one sample covers every hold pattern") {
  const auto g=mltest::load_distribution_golden("pearson4");
  const auto x=mltest::as_span(g.data);
  const std::array<double,4> p{{g.estimates.at("location"),g.estimates.at("scale"),
      g.estimates.at("m"),g.estimates.at("nu")}};
  for (int mask=0;mask<16;++mask) {
    CAPTURE(mask);
    const auto held=[&](int j) {return mask&(1<<j) ? p[j] : NAN;};
    const auto r=cppunivariate::pearson4_mle(x,held(0),held(1),held(2),held(3));
    REQUIRE(r.status==cppunivariate::Pearson4Status::Ok);
    const std::array<double,4> observed{{r.location,r.scale,r.m,r.nu}};
    for (int j=0;j<4;++j) {
      if (mask&(1<<j)) CHECK(observed[j]==p[j]);
      CHECK(observed[j]==doctest::Approx(p[j]).epsilon(mltest::kGolden_pearson4));
    }
    CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_pearson4));
    CHECK(cppunivariate::outcome(r).certified==((mask&3)==3));
    CHECK(cppunivariate::outcome(r).uniqueness_known==((mask&3)==3));
  }
}

TEST_CASE("pearson4: collapse, fixed coefficients and sample ties") {
  namespace c=cppunivariate;
  const std::vector<double> half{1,1,3,4},pair{1,1,3,3},atom{1,1,1,3},constant{4,4};
  const auto x=mltest::as_span(half);
  CHECK(c::pearson4_mle(mltest::as_span(atom)).status==c::Pearson4Status::Unbounded);
  CHECK(c::pearson4_mle(mltest::as_span(constant),0,1).status==c::Pearson4Status::Unbounded);
  CHECK(c::pearson4_mle(x,1).status==c::Pearson4Status::Unbounded);
  CHECK(c::pearson4_mle(x,1,NAN,1,-2).status==c::Pearson4Status::Unattained);
  CHECK(c::pearson4_mle(x,NAN,NAN,1).status==c::Pearson4Status::Unattained);
  CHECK(c::pearson4_mle(x,NAN,NAN,.75,0).status==c::Pearson4Status::Unbounded);
  const auto cauchy=c::pearson4_mle(mltest::as_span(pair),NAN,NAN,1,0);
  REQUIRE(cauchy.status==c::Pearson4Status::Ok);
  CHECK_FALSE(c::outcome(cauchy).unique);
  CHECK(cauchy.maximizers.size==1);
  CHECK(cauchy.maximizers.dimension==4);
  CHECK(c::pearson4_mle(x,1,1,.5,0).status==c::Pearson4Status::InvalidArgument);
  CHECK(c::pearson4_mle(x,1,-1).status==c::Pearson4Status::InvalidArgument);
  CHECK(c::outcome(c::pearson4_mle(x,1,1,NAN,NAN,1e-10,1)).kind==c::OutcomeKind::Budget);
}

TEST_CASE("pearson4: Student subfamily, reflection and concentration") {
  namespace d=cppunivariate::distributions;
  for (double x:{-2.,-.5,0.,1.,5.}) {
    CHECK(d::dpearson4(x,0,2,2.5,0,true)==doctest::Approx(d::dlst(x,0,1,4,true)).epsilon(1e-12));
    CHECK(d::ppearson4(x,0,2,2.5,0,true,true)==doctest::Approx(d::plst(x,0,1,4,true,true)).epsilon(1e-12));
    CHECK(d::ppearson4(x,0,2,2.5,3,true,true)==doctest::Approx(d::ppearson4(-x,0,2,2.5,-3,false,true)).epsilon(1e-12));
  }
  for (double m:{.5001,2.,1e5,1e8}) {
    for (double v:{-2.,2.}) {
      const auto q=d::qpearson4(.01,0,1,m,v,true,false);
      if (m==.5001 && v>0) CHECK(q==-INFINITY);
      else CHECK(d::ppearson4(q,0,1,m,v,true,false)==doctest::Approx(.01).epsilon(1e-10));
    }
  }
}

TEST_CASE("pearson4: the free fit refuses two distinct observations") {
  namespace c=cppunivariate;
  const std::vector<double> x{0,1};
  CHECK(c::outcome(c::pearson4_mle(mltest::as_span(x))).reason==c::OutcomeReason::Unsupported);
}
