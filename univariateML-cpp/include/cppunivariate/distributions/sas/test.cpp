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
  CHECK(c::sas_mle(k,-1,NAN,NAN,1).status==c::SasStatus::LogAsinhLimit);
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

TEST_CASE("sas: the large-scale limit distinguishes two knots from a spike") {
  namespace c=cppunivariate;
  const std::vector<double> v{-1,1}, k{1,1}, uneven{1,-1,1}, shifted{5,5,13}, off{-1,1.25};
  const auto x=mltest::as_span(v);
  for (double e:{double(NAN),0.}) {
    const auto f=c::sas_mle(x,0,NAN,e);
    REQUIRE(f.status==c::SasStatus::AsinhLimit);
    CHECK(c::outcome(f).certified);
    CHECK(c::outcome(f).kind==c::OutcomeKind::Limit);
    const auto& d=f.stop_detail;
    REQUIRE(d.limit_model==c::StopModel::AsinhNormal);
    REQUIRE(d.limit_coef.size()==2);
    CHECK(std::abs(d.limit_coef[0])<1e-13);
    CHECK(d.limit_coef[1]==doctest::Approx(1.0121811951102258).epsilon(1e-12));
    CHECK(d.limit_loglik==doctest::Approx(-2.3507911012643774).epsilon(1e-12));
  }
  const auto a=c::sas_mle(mltest::as_span(uneven),0);
  const auto b=c::sas_mle(mltest::as_span(shifted),9);
  REQUIRE(a.status==c::SasStatus::AsinhLimit);
  REQUIRE(b.status==c::SasStatus::AsinhLimit);
  CHECK(b.stop_detail.limit_coef[0]==doctest::Approx(9-4*a.stop_detail.limit_coef[0]));
  CHECK(b.stop_detail.limit_coef[1]==doctest::Approx(4*a.stop_detail.limit_coef[1]));
  CHECK(b.stop_detail.limit_loglik==doctest::Approx(a.stop_detail.limit_loglik-3*std::log(4.)));
  CHECK(c::sas_mle(mltest::as_span(k),0).status==c::SasStatus::Unbounded);
  CHECK(c::sas_mle(mltest::as_span(k),0,NAN,.5).status==c::SasStatus::AsinhLimit);
  CHECK(c::sas_mle(mltest::as_span(off),0).status==c::SasStatus::AsinhLimit);
  CHECK(c::sas_mle(mltest::as_span(off),0,NAN,.5).status!=c::SasStatus::AsinhLimit);
  CHECK(c::sas_mle(x,std::numeric_limits<double>::denorm_min(),NAN,0).status!=c::SasStatus::AsinhLimit);
  CHECK(c::sas_mle(x,0,NAN,NAN,NAN,1e-10,1).status==c::SasStatus::IterationFailure);
  CHECK(c::sas_mle(x,0,1).status==c::SasStatus::Ok);
  CHECK(c::sas_mle(x,0,NAN,0,1).status==c::SasStatus::Ok);
}

TEST_CASE("sas: one-sided limits fit the log distances at zero scale") {
  namespace c=cppunivariate;
  for (double sign:{1.,-1.}) {
    const std::vector<double> v{sign,1.1*sign,1.2*sign}, pair{sign,2*sign}, constant{sign,sign};
    const auto f=c::sas_mle(mltest::as_span(v),0,NAN,NAN,1);
    REQUIRE(f.status==c::SasStatus::LogAsinhLimit);
    CHECK(c::outcome(f).kind==c::OutcomeKind::Limit);
    CHECK(c::outcome(f).certified);
    const auto& d=f.stop_detail;
    CHECK(d.limit_model==(sign>0 ? c::StopModel::TranslatedExpAsinh : c::StopModel::ReflectedExpAsinh));
    REQUIRE(d.limit_coef.size()==3);
    CHECK(d.limit_coef[0]==0);
    CHECK(d.limit_coef[1]==doctest::Approx(.09116220971091267).epsilon(1e-12));
    CHECK(d.limit_coef[2]==1);
    CHECK(d.limit_loglik==doctest::Approx(-3.0344818668049953).epsilon(1e-12));
    const auto g=c::sas_mle(mltest::as_span(pair),0);
    REQUIRE(g.status==c::SasStatus::LogAsinhLimit);
    CHECK(g.stop_detail.limit_coef[1]==doctest::Approx(std::log(2.)/2));
    CHECK(g.stop_detail.limit_coef[2]==doctest::Approx(1.0121811951102258*std::log(2.)/2));
    CHECK(c::sas_mle(mltest::as_span(constant),0,NAN,NAN,.5).stop_detail.limit_loglik==
          doctest::Approx(-2*(std::log(2.)+c::sas_detail::half_log_tau)));
    CHECK(c::sas_mle(mltest::as_span(v),0,NAN,0,1).status==c::SasStatus::Ok);
    CHECK(c::sas_mle(mltest::as_span(v),sign).status==c::SasStatus::Unbounded);
  }
}

TEST_CASE("sas: symmetric shape holds can prove uniqueness or leave real location ties") {
  namespace c=cppunivariate;
  const std::vector<double> v{-3,-1,0,.25,1,2,6}, pair{-10,10}, k{2,2};
  const auto x=mltest::as_span(v);
  for (auto f:{c::sas_mle(x,0,NAN,0,.4),c::sas_mle(x,NAN,2,0,1.2),
               c::sas_mle(x,NAN,NAN,0,1.2),c::sas_mle(mltest::as_span(k),NAN,1,.2,.7)}) {
    REQUIRE(f.status==c::SasStatus::Ok);
    CHECK(c::outcome(f).certified);
    CHECK(c::outcome(f).unique);
  }
  const auto tied=c::sas_mle(mltest::as_span(pair),NAN,1,0,.25);
  CHECK_FALSE(c::outcome(tied).certified);
  const auto ll=[&](double m) {
    return c::distributions::dsas(-10,m,1,0,.25,true)+c::distributions::dsas(10,m,1,0,.25,true);
  };
  CHECK(ll(10)==ll(-10));
  CHECK(ll(10)>ll(0));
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

TEST_CASE("sas: a free location competes with the log-distance limits") {
  namespace c=cppunivariate;
  // Independent maximization of the limiting density at delta = 0.8.
  const std::vector<double> two{0,1},tie{0,0,1};
  const auto a=c::sas_mle(mltest::as_span(two),NAN,NAN,NAN,.8);
  REQUIRE(a.status==c::SasStatus::LogAsinhLimit);
  CHECK_FALSE(c::outcome(a).certified);
  CHECK(a.stop_detail.limit_loglik==doctest::Approx(-.42636).epsilon(1e-5));
  const auto b=c::sas_mle(mltest::as_span(tie),NAN,NAN,NAN,.8);
  REQUIRE(b.status==c::SasStatus::LogAsinhLimit);
  CHECK(b.stop_detail.limit_model==c::StopModel::TranslatedExpAsinh);
  CHECK(b.stop_detail.limit_loglik==doctest::Approx(.90157).epsilon(1e-5));
}
