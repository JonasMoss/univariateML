#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/sas/mle.hpp"
#include "cppunivariate/distributions/sas/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("sas: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("sas",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dsas(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::psas(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qsas(x,p[0],p[1],p[2],p[3],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rsas(rng,p[0],p[1],p[2],p[3]);},1e-10);
}

TEST_CASE("sas: conditional golden and all 16 hold patterns") {
  const auto g=mltest::load_distribution_golden("sas");
  const auto x=mltest::as_span(g.data);
  const std::array<double,4> theta{{g.estimates.at("mu"),g.estimates.at("sigma"),
      g.estimates.at("epsilon"),g.estimates.at("delta")}};
  for (int mask=0;mask<16;++mask) {
    CAPTURE(mask);
    const auto held=[&](int j) {return (mask>>j)&1 ? theta[j] : NAN;};
    const auto r=cppunivariate::sas_mle(x,held(0),held(1),held(2),held(3));
    if (!(mask & 11)) {
      CHECK(r.status==cppunivariate::SasStatus::Unbounded);
      continue;
    }
    REQUIRE(r.status==cppunivariate::SasStatus::Ok);
    const std::array<double,4> observed{{r.mu,r.sigma,r.epsilon,r.delta}};
    for (int j=0;j<4;++j) {
      if ((mask>>j)&1) CHECK(observed[j]==theta[j]);
      if (mask==8) CHECK(observed[j]==doctest::Approx(theta[j]).epsilon(mltest::kGolden_sas).scale(0));
    }
    CHECK(r.logLik>=g.logLik-1e-9);
    if (mask==8) {
      CHECK_FALSE(cppunivariate::outcome(r).certified);
      CHECK_FALSE(cppunivariate::outcome(r).uniqueness_known);
      CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_sas));
    }
    CHECK(cppunivariate::outcome(r).certified==((mask & 3)==3));
    if (mask==15) CHECK(r.iterations==0);
  }
}

TEST_CASE("sas: the normal subfamily and reflection") {
  namespace d=cppunivariate::distributions;
  const std::vector<double> v{-3,-1,0,.25,1,2,6};
  const auto x=mltest::as_span(v);
  const auto a=cppunivariate::sas_mle(x,NAN,NAN,0,1);
  const auto b=cppunivariate::norm_mle(x);
  REQUIRE(a.status==cppunivariate::SasStatus::Ok);
  CHECK(cppunivariate::outcome(a).certified);
  CHECK(a.mu==b.mean);
  CHECK(a.sigma==b.sd);
  CHECK(a.logLik==b.logLik);
  for (double y:v) {
    CHECK(d::dsas(y,-1,2,0,1,true)==d::dnorm(y,-1,2,true));
    CHECK(d::psas(y,-1,2,0,1,false,true)==d::pnorm(y,-1,2,false,true));
    CHECK(d::dsas(y,-1,2,.6,.7,true)==d::dsas(-y,1,2,-.6,.7,true));
    CHECK(d::psas(y,-1,2,.6,.7,true,true)==d::psas(-y,1,2,-.6,.7,false,true));
  }
  for (bool lower:{false,true}) for (double lp:{-.01,-2.,-800.,-10000.,-1e100}) {
    CHECK(d::qsas(lp,-1,2,0,1,lower,true)==d::qnorm(lp,-1,2,lower,true));
    const double q=d::qsas(lp,-1,2,.6,.7,lower,true);
    CHECK(q==-d::qsas(lp,1,2,-.6,.7,!lower,true));
    CHECK(d::psas(q,-1,2,.6,.7,lower,true)==doctest::Approx(lp).epsilon(1e-12));
  }
}

TEST_CASE("sas: scaled transforms and domain checks") {
  namespace d=cppunivariate::distributions;
  // The two shape terms almost cancel at this binary64 observation.
  const double tail=d::psas(.028295231154891156,-1,.875,1e6,1e6,true,false);
  CHECK(std::abs(tail/1.0000000000820878e-300-1)<1e-11);
  const double tiny=std::numeric_limits<double>::denorm_min();
  CHECK(d::dsas(tiny,0,tiny,0,.5,true)+std::log(tiny)==
        doctest::Approx(d::dsas(1,0,1,0,.5,true)).epsilon(1e-12));
  const double q=d::qsas(.5,0,1e-300,712,1,true,false);
  CHECK(std::isfinite(q));
  CHECK(d::psas(q,0,1e-300,712,1,true,false)==doctest::Approx(.5).epsilon(1e-13));
  CHECK(d::qsas(.5,0,1e300,1e-200,1e300,true,false)==doctest::Approx(1e-200).scale(0).epsilon(1e-13));
  CHECK(d::psas(1e-200,0,1e300,1e-200,1e300,true,false)==.5);
  CHECK(d::qsas(0,1,2,.4,1,false,false)==INFINITY);
  CHECK(d::qsas(0,1,2,.4,1,false,true)==-INFINITY);
  CHECK(std::isnan(d::psas(1,0,0,1,1,true,false)));
  CHECK(std::isnan(d::dsas(1,0,1,1,-1,true)));
  CHECK(std::isnan(d::qsas(2,0,1,1,1,true,false)));
}

TEST_CASE("sas: conditional existence and accuracy decisions") {
  namespace c=cppunivariate;
  const std::vector<double> v{-3,-1,0,.25,1,2,6}, constant{2,2,2};
  const auto x=mltest::as_span(v), k=mltest::as_span(constant);
  CHECK(c::sas_mle(x,0,NAN,2).status==c::SasStatus::Unbounded);
  CHECK(c::sas_mle(k,-1,2).status==c::SasStatus::Unbounded);
  CHECK(c::sas_mle(k,2,1,0).status==c::SasStatus::Unbounded);
  CHECK(c::sas_mle(k,NAN,NAN,0,1).status==c::SasStatus::Unbounded);
  CHECK(c::sas_mle(k,-1,NAN,NAN,1).status==c::SasStatus::Unattained);
  const auto one=c::sas_mle(k,-1,2,NAN,.75);
  REQUIRE(one.status==c::SasStatus::Ok);
  CHECK(one.epsilon==doctest::Approx(.75*std::asinh(1.5)));
  CHECK(c::outcome(one).certified);
  CHECK(c::sas_mle(x,NAN,0).status==c::SasStatus::InvalidArgument);
  CHECK(c::sas_mle(x,0,1,NAN,NAN,1e-10,1).status==c::SasStatus::IterationFailure);
  const auto f=c::sas_mle(x,0,1);
  REQUIRE(f.status==c::SasStatus::Ok);
  CHECK(c::outcome(f).certified);
  std::vector<double> w;
  for (double y:v) w.push_back(10-8*y);
  const auto g=c::sas_mle(mltest::as_span(w),10,8);
  REQUIRE(g.status==c::SasStatus::Ok);
  CHECK(g.epsilon==doctest::Approx(-f.epsilon).epsilon(1e-11));
  CHECK(g.delta==doctest::Approx(f.delta).epsilon(1e-11));
  CHECK(g.logLik==doctest::Approx(f.logLik-v.size()*std::log(8.)).epsilon(1e-12));
}

TEST_CASE("sas: score and observed information agree with central differences") {
  namespace s=cppunivariate::sas_detail;
  const std::vector<s::Real> x{-1.5,-.5,0,.25,1,2,4};
  const s::Point p{{.45,.23,-.16,.87}};
  const auto f=s::evaluate(x,p,true);
  const s::Real h=1e-5;
  for (int i=0;i<4;++i) {
    s::Point a=p,b=p;
    a[i]-=h; b[i]+=h;
    const auto u=s::evaluate(x,a,true),v=s::evaluate(x,b,true);
    CHECK(std::abs((v.value-u.value)/(2*h)-f.score[i])<1e-8);
    for (int j=0;j<=i;++j)
      CHECK(std::abs((u.score[j]-v.score[j])/(2*h)-f.info[i][j])<1e-8);
  }
}
