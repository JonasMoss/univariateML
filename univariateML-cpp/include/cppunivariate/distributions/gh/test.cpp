#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/gh/mle.hpp"
#include "cppunivariate/distributions/gh/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("gh: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("gh",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dgh(x,p[0],p[1],p[2],p[3],p[4],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::pgh(x,p[0],p[1],p[2],p[3],p[4],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qgh(x,p[0],p[1],p[2],p[3],p[4],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rgh(rng,p[0],p[1],p[2],p[3],p[4]);},1e-10);
}

TEST_CASE("gh: mixture agrees with NIG and hyperbolic without delegation") {
  for (double l:{-.5,1.}) {
    const cppunivariate::gh_detail::Law law(l,2.,.55,1.25);
    for (double x:{-45.,-1.,0.,2.,35.}) {
      CAPTURE(l);
      CAPTURE(x);
      const double ref=l==1 ? cppunivariate::distributions::dhyperbolic(x,2,.55,1.25,0,true)
                            : cppunivariate::distributions::dnig(x,2,.55,1.25,0,true);
      CHECK(double(law.log_density(x))==doctest::Approx(ref).epsilon(1e-11));
      const auto tails=cppunivariate::gh_detail::tails(law,x);
      for (bool lower:{true,false}) {
        const double lp=l==1 ? cppunivariate::distributions::phyperbolic(x,2,.55,1.25,0,lower,true)
                             : cppunivariate::distributions::pnig(x,2,.55,1.25,0,lower,true);
        CHECK((lower ? tails.lower : tails.upper)==doctest::Approx(lp).epsilon(1e-11));
      }
    }
  }
}

TEST_CASE("gh: reflection, deep log tails, invalid parameters and symmetric quantiles") {
  namespace d=cppunivariate::distributions;
  for (double y:{-10.,-.25,0.,.25,10.}) {
    CHECK(d::dgh(2+y,.25,1.5,-1.4,.01,2,true)==
          doctest::Approx(d::dgh(2-y,.25,1.5,1.4,.01,2,true)).epsilon(1e-12));
    CHECK(d::pgh(2+y,.25,1.5,-1.4,.01,2,true,true)==
          doctest::Approx(d::pgh(2-y,.25,1.5,1.4,.01,2,false,true)).epsilon(1e-12));
  }
  for (bool lower:{true,false}) {
    const double x=d::qgh(-10000,-.75,2,1.85,.4,1.,lower,true);
    CHECK(d::pgh(x,-.75,2,1.85,.4,1.,lower,true)==doctest::Approx(-10000.).epsilon(1e-11));
    CHECK(d::qgh(.5,2,2,0,2,3,lower,false)==3);
    const double near=d::qgh(-std::log(2.),0,1,0,1,0,lower,true);
    CHECK((lower ? near : -near)>0);
  }
  CHECK(std::isnan(d::dgh(0,1,1,1,1,0,true)));
  CHECK(std::isnan(d::pgh(0,2,1,0,0,0,true,true)));
  CHECK(std::isnan(d::qgh(-1,2,1,0,1,0,true,false)));
}

TEST_CASE("gh: a concentrated mixing mode with overflowing squared rates") {
  namespace d=cppunivariate::distributions;
  // Log-kernel peak bounds, see the independent calculation in #158.
  const double a=1.189927540977816e82, b=-1.1899275409778158e82;
  for (const auto& row : std::array<std::array<double,3>,3>{{
      {-7.070762681038584e89,-1.93571491690082875e134,1},
      {-7.070762680948423e89,-2.90405341369196146e127,0},
      {-7.070762680948357e89,-2.40666227808207070e128,0}}}) {
    const double x=row[0], ref=row[1];
    CAPTURE(x);
    for (double l:{-a,a}) {
      CHECK(std::abs(d::dgh(x,l,a,b,a,-a,true)/ref-1)<1e-11);
      CHECK(std::abs(d::pgh(x,l,a,b,a,-a,row[2]!=0,true)/ref-1)<1e-11);
    }
  }
}

TEST_CASE("gh: quantiles with a broad log variance") {
  namespace d=cppunivariate::distributions;
  // Independent bounds using the index-zero density (#157).
  const double z=3.5889952566836855e-73;
  for (const auto& row : std::array<std::array<double,2>,2>{{
      {.546096186597905,-2.26875961590729614e-60},
      {.49148656793811457,9.00727407954652413e-71}}}) {
    CAPTURE(row[0]);
    const double q=d::qgh(row[0],z,2*z,z,z,-z,false,false);
    CHECK(std::abs(q/row[1]-1)<1e-10);
    const double r=d::qgh(std::log(row[0]),z,2*z,-z,z,z,true,true);
    CHECK(std::abs(r/row[1]+1)<1e-10);
  }
  // The other side of the initial bracket requires outward expansion.
  const double q=d::qgh(.015,z,2*z,z,z,-z,false,false);
  CHECK(std::abs(d::pgh(q,z,2*z,z,z,-z,false,false)-.015)<1e-13);
}

TEST_CASE("gh: unrestricted spike, multiplicity and conditional subfamilies") {
  const std::vector<double> data{-1,0,0,0,1}, constant{1,1};
  const auto x=mltest::as_span(data);
  for (double l:{std::numeric_limits<double>::quiet_NaN(),.25,.5,0.,-.7}) {
    const auto fit=cppunivariate::gh_mle(x,l,2,.2,NAN,0);
    CHECK(fit.status==cppunivariate::GhStatus::Unbounded);
    CHECK(cppunivariate::outcome(fit).certified);
  }
  CHECK_FALSE(cppunivariate::gh_detail::spike(x,-.75,0));
  CHECK_FALSE(cppunivariate::gh_detail::spike(x,.25,.25));
  CHECK(cppunivariate::gh_mle(mltest::as_span(constant),NAN,1,0,1,1).status==
        cppunivariate::GhStatus::Unbounded);
  CHECK(cppunivariate::gh_mle(x,NAN,1,2).status==cppunivariate::GhStatus::InvalidArgument);
  CHECK(cppunivariate::gh_mle(x,2,2,NAN,1,0).beta==doctest::Approx(0).epsilon(1e-12));
  const std::vector<double> four{0,1,2,3};
  // The nearest double to -1/6 is just above the exact threshold.
  for (double mu:{0.,double(NAN)}) {
    CHECK(cppunivariate::gh_detail::spike(mltest::as_span(four),-1./6,mu));
    CHECK_FALSE(cppunivariate::gh_detail::spike(mltest::as_span(four),std::nextafter(-1./6,-1.),mu));
  }
  const std::vector<double> adjacent{std::nextafter(1.,2.),1.};
  CHECK(cppunivariate::gh_mle(mltest::as_span(adjacent),2,NAN,0,1,1,1e-10,1).status!=
        cppunivariate::GhStatus::Unbounded);
  const std::vector<double> two{-1,1};
  const auto normal=cppunivariate::gh_mle(mltest::as_span(two),1,NAN,NAN,NAN,0);
  CHECK(normal.status==cppunivariate::GhStatus::Limit);
  CHECK(normal.stop_detail.limit_model==cppunivariate::StopModel::Norm);
  CHECK(cppunivariate::outcome(normal).certified);
  const auto ig=cppunivariate::gh_mle(x,-.5,2,NAN,1,0);
  const auto direct=cppunivariate::nig_mle(x,1e-10,200,2,NAN,1,0);
  REQUIRE(ig.status==cppunivariate::GhStatus::Ok);
  CHECK(ig.logLik==direct.logLik);
  CHECK(ig.beta==direct.beta);
  CHECK(cppunivariate::outcome(ig).certified==cppunivariate::outcome(direct).certified);
}

TEST_CASE("gh: shrinking scale with diverging drift, and constant samples") {
  namespace c=cppunivariate;
  for (double s:{-1.,1.}) {
    const std::vector<double> data{0,0,s,2*s,3*s};
    const auto x=mltest::as_span(data);
    for (double l:{-.6,.75,std::nextafter(1.,0.)}) {
      CHECK(c::gh_mle(x,l).status==c::GhStatus::Unbounded);
      CHECK(c::gh_mle(x,l,NAN,NAN,NAN,0).status==c::GhStatus::Unbounded);
      CHECK(c::gh_mle(x,l,2,NAN,NAN,0,1e-10,1).status!=c::GhStatus::Unbounded);
      CHECK(c::gh_mle(x,l,NAN,0,NAN,0,1e-10,1).status!=c::GhStatus::Unbounded);
      CHECK_FALSE(c::gh_detail::endpoint_spike(x,l,s));
    }
    CHECK_FALSE(c::gh_detail::endpoint_spike(x,-.6,3*s));
    CHECK_FALSE(c::gh_detail::endpoint_spike(x,1,NAN));
  }
  const std::vector<double> four{0,1,2,3}, ties{0,0,1,2}, same{1,1,1};
  CHECK(c::gh_detail::endpoint_spike(mltest::as_span(four),-1./3,0));
  CHECK_FALSE(c::gh_detail::endpoint_spike(mltest::as_span(four),std::nextafter(-1./3,-1.),0));
  CHECK_FALSE(c::gh_detail::endpoint_spike(mltest::as_span(ties),-1,0));
  CHECK(c::gh_detail::endpoint_spike(mltest::as_span(ties),std::nextafter(-1.,0.),0));
  CHECK(c::gh_mle(mltest::as_span(same),2,NAN,NAN,1,0).status==c::GhStatus::Unbounded);
  const auto vg=c::gh_mle(mltest::as_span(same),2,2,NAN,NAN,1);
  REQUIRE(vg.status==c::GhStatus::Limit);
  CHECK(vg.stop_detail.limit_model==c::StopModel::VarianceGamma);
  CHECK(vg.stop_detail.limit_loglik==doctest::Approx(-3*std::log(2.)).epsilon(1e-12));
}

TEST_CASE("gh: exact tilt endpoint, reflected skew t density and location certificate") {
  namespace c=cppunivariate;
  const double tiny=std::numeric_limits<double>::denorm_min();
  for (double sign:{-1.,1.}) {
    std::vector<double> data{0,sign,2*sign};
    const auto x=mltest::as_span(data);
    const auto fit=c::gh_mle(x,-2,2,NAN,1,0);
    REQUIRE(fit.status==c::GhStatus::Limit);
    CHECK(c::outcome(fit).certified);
    CHECK(fit.stop_detail.limit_model==c::StopModel::GhSkewT);
    CHECK(fit.stop_detail.limit_coef[1]==2*sign);
    CHECK(fit.stop_detail.limit_loglik==doctest::Approx(-4.086280720285978).epsilon(1e-12));
    CHECK(c::gh_detail::TiltSample(x,0).endpoint(-1,2,1)==0);
    data[0]=-sign*tiny;
    CHECK(c::gh_detail::TiltSample(x,0).endpoint(-2,2,1)==0);
    data[0]=sign*tiny;
    CHECK(c::gh_detail::TiltSample(x,0).endpoint(-2,2,1)==sign);
  }
  const std::vector<double> sym{-2,-1,0,1,2};
  const auto loc=c::gh_mle(mltest::as_span(sym),2,2,0,1);
  REQUIRE(loc.status==c::GhStatus::Ok);
  CHECK(c::outcome(loc).certified);
  CHECK(loc.mu==doctest::Approx(0));
}

TEST_CASE("gh: tilt score near the boundary and after exact cancellation") {
  namespace c=cppunivariate;
  for (double s:{-1.,1.}) {
    std::vector<double> y(3,s*90);
    const auto x=mltest::as_span(y);
    const auto lost=c::gh_mle(x,-1.01,2,NAN,1,0);
    CHECK(lost.status==c::GhStatus::TiltResolution);
    CHECK(c::outcome(lost).reason==c::OutcomeReason::Evaluation);
    CHECK_FALSE(c::outcome(lost).certified);
    // At index -3/2, E(X) = beta/(1+sqrt(alpha^2-beta^2)).
    std::fill(y.begin(),y.end(),s*1.9999998);
    const auto near=c::gh_mle(x,-1.5,2,NAN,1,0);
    REQUIRE(near.status==c::GhStatus::Ok);
    CHECK(near.beta==s*(2-11*std::numeric_limits<double>::epsilon()));
    CHECK(c::outcome(near).certified);
    y[0]=1e30; y[1]=s*1.8; y[2]=-1e30;
    const auto small=c::gh_mle(x,-1.5,5,NAN,1,0);
    REQUIRE(small.status==c::GhStatus::Ok);
    CHECK(small.beta==doctest::Approx(3*s).epsilon(1e-12));
    CHECK(c::gh_mle(x,-1.5,5,NAN,1,0,1e-10,1).status==c::GhStatus::IterationFailure);
  }
}

TEST_CASE("gh: conditional golden and all 32 hold patterns") {
  const auto g=mltest::load_distribution_golden("gh");
  const auto x=mltest::as_span(g.data);
  const std::array<double,5> theta{{g.estimates.at("lambda"),g.estimates.at("alpha"),
      g.estimates.at("beta"),g.estimates.at("delta"),g.estimates.at("mu")}};
  for (int mask=0;mask<32;++mask) {
    CAPTURE(mask);
    const auto held=[&](int j) {return (mask>>j)&1 ? theta[j] : NAN;};
    const auto r=cppunivariate::gh_mle(x,held(0),held(1),held(2),held(3),held(4));
    if (!(mask & 25)) {
      CHECK(r.status==cppunivariate::GhStatus::Unbounded);
      continue;
    }
    REQUIRE(r.status==cppunivariate::GhStatus::Ok);
    const std::array<double,5> observed{{r.lambda,r.alpha,r.beta,r.delta,r.mu}};
    for (int j=0;j<5;++j) {
      if ((mask>>j)&1) CHECK(observed[j]==theta[j]);
      if (mask==1) CHECK(observed[j]==doctest::Approx(theta[j]).epsilon(mltest::kGolden_gh).scale(0));
    }
    CHECK(r.logLik>=g.logLik-1e-9);
    if (mask==1) {
      CHECK_FALSE(cppunivariate::outcome(r).certified);
      CHECK_FALSE(cppunivariate::outcome(r).uniqueness_known);
      CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_gh));
    }
    if (mask==31) CHECK(r.iterations==0);
  }
}

TEST_CASE("gh: concentrated drift and extreme log quantiles from sweep 145") {
  namespace d=cppunivariate::distributions;
  // 80-digit Bessel density and direct integration in observation units.
  const double l=.08079371343379253,a=.732338220780716,b=.6656517019595609;
  const double delta=5.807106633454744e21, x=1.2660061162333192e22;
  CHECK(d::dgh(x,l,a,b,delta,2,true)==doctest::Approx(-43.87005636283364678).epsilon(1e-11));
  CHECK(d::pgh(x,l,a,b,delta,2,false,true)==doctest::Approx(-19.11977606247940807).epsilon(1e-11));
  CHECK(d::qgh(-19.11977606247940807,l,a,b,delta,2,false,true)==doctest::Approx(x).epsilon(1e-12));
  for (bool lower:{false,true}) {
    const double q=d::qgh(-1e200,2,1e200,0,1e-200,0,lower,true);
    CHECK(q==doctest::Approx(lower ? -1. : 1.).epsilon(1e-12));
  }
}

TEST_CASE("gh: a held index above one competes with the gamma limits") {
  namespace c=cppunivariate;
  for (double d:{1.,1e200}) {
    const std::vector<double> x{0,d};
    const auto r=c::gh_mle(mltest::as_span(x),2);
    REQUIRE(r.status==c::GhStatus::Limit);
    CHECK_FALSE(c::outcome(r).certified);
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(4*std::log(2)-4-2*std::log(d)).epsilon(1e-12));
  }
}
