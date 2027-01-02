#include "cppunivariate/distributions/gandh/mle.hpp"
#include "test_support.hpp"
#include <array>
#include <vector>

TEST_CASE("gandh: d/p/q/r against the truth table") {
  namespace d=cppunivariate::distributions;
  mltest::check_dpqr_truth("gandh",
    [](double x,const std::vector<double>& p,bool l){return d::dgandh(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return d::pgandh(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return d::qgandh(x,p[0],p[1],p[2],p[3],t,l);},
    [](d::StdRng<>& rng,const std::vector<double>& p){return d::rgandh(rng,p[0],p[1],p[2],p[3]);});
}

TEST_CASE("gandh: conditional golden and all hold patterns") {
  namespace c=cppunivariate;
  const auto data=mltest::load_distribution_golden("gandh");
  const auto x=mltest::as_span(data.data);
  const std::array<double,4> theta{{data.estimates.at("mu"),data.estimates.at("sigma"),
                                   data.estimates.at("g"),data.estimates.at("h")}};
  for (int mask=0;mask<16;++mask) {
    CAPTURE(mask);
    const auto hold=[&](int j) {return mask & (1<<j) ? theta[j] : NAN;};
    const auto fit=c::gandh_mle(x,hold(0),hold(1),hold(2),hold(3));
    if (mask==0 || (mask & (mask-1))==0) {
      CHECK(fit.status==c::GandhStatus::Unbounded);
      CHECK(c::outcome(fit).reason==c::OutcomeReason::Unbounded);
      continue;
    }
    REQUIRE(fit.status==c::GandhStatus::Ok);
    CHECK(c::outcome(fit).certified==(mask==15));
    CHECK(c::outcome(fit).uniqueness_known==(mask==15));
    const std::array<double,4> actual{{fit.mu,fit.sigma,fit.g,fit.h}};
    for (int i=0;i<4;++i) {
      if (mask & (1<<i)) CHECK(actual[i]==theta[i]);
      if (mask==12) CHECK(actual[i]==doctest::Approx(theta[i]).epsilon(1e-10).scale(0));
    }
    CHECK(fit.logLik>=data.logLik-1e-8);
    if (mask==12) CHECK(fit.logLik==doctest::Approx(data.logLik).epsilon(1e-10));
  }
}

TEST_CASE("gandh: shape limits, normal identity and both log tails") {
  namespace d=cppunivariate::distributions;
  for (bool lower:{false,true}) {
    for (double lp:{-.01,-2.,-800.,-10000.}) {
      const double x=d::qgandh(lp,-1,2,.35,.01,lower,true);
      CHECK(x==-d::qgandh(lp,1,2,-.35,.01,!lower,true));
      CHECK(d::pgandh(x,-1,2,.35,.01,lower,true)==doctest::Approx(lp).epsilon(1e-11));
      CHECK(d::dgandh(x,-1,2,.35,.01,true)==d::dgandh(-x,1,2,-.35,.01,true));
      CHECK(d::qgandh(lp,-1,2,0,0,lower,true)==d::qnorm(lp,-1,2,lower,true));
    }
    CHECK(d::pgandh(2,-1,2,0,0,lower,true)==d::pnorm(2,-1,2,lower,true));
  }
  CHECK(d::dgandh(2,-1,2,0,0,true)==d::dnorm(2,-1,2,true));
  CHECK(d::qgandh(0,-1,2,.2,.2,true,false)==-INFINITY);
  CHECK(d::qgandh(1,-1,2,.2,.2,true,false)==INFINITY);
  CHECK(std::isnan(d::dgandh(2,-1,0,.35,.2,true)));
  CHECK(std::isnan(d::qgandh(1.1,-1,2,.35,.2,true,false)));
  CHECK(std::isnan(d::pgandh(2,-1,2,.35,-.1,true,false)));
  CHECK(d::qgandh(0,2,1,.5,0,true,false)==0);
  CHECK(d::qgandh(1,-2,1,-.5,0,true,false)==0);
  CHECK(d::pgandh(0,2,1,.5,0,true,true)==-INFINITY);
  CHECK(d::dgandh(0,2,1,.5,0,false)==0);
  CHECK(std::isfinite(d::pgandh(1e-20,2,1,.5,0,true,true)));
  const double q=d::qgandh(-800,2,1,.5,0,true,true);
  CHECK(q>0);
  CHECK(d::pgandh(q,2,1,.5,0,true,true)==doctest::Approx(-800).epsilon(1e-12));
  const double small=d::qgandh(-10000,1,1,1,1e-40,true,true);
  CHECK(small<0);
  CHECK(d::pgandh(small,1,1,1,1e-40,true,true)==doctest::Approx(-10000).epsilon(1e-12));
  // With h positive the limiting lognormal endpoint is interior.
  // Direct normal-coordinate bisection at 350 decimal digits (truth.py).
  CHECK(d::pgandh(-1,0,1,1,1e-200,true,true)==doctest::Approx(-100805.79157259581).epsilon(1e-12));
  CHECK(d::dgandh(-1,0,1,1,1e-200,true)==doctest::Approx(-100350.69286063065).epsilon(1e-12));
}

TEST_CASE("gandh: conditional reference, reflection, stops and controls") {
  namespace c=cppunivariate;
  const std::vector<double> v{-3,-1,0,.25,1,2,6},constant{2,2,2};
  const auto x=mltest::as_span(v);
  const auto n=c::gandh_mle(x,NAN,NAN,0,0);
  REQUIRE(n.status==c::GandhStatus::Ok);
  CHECK(n.logLik==c::norm_mle(x).logLik);
  CHECK(c::outcome(n).certified);
  // The independent symbolic reference solves the score at 50 digits.
  const auto a=c::gandh_mle(x,NAN,NAN,.35,.2);
  REQUIRE(a.status==c::GandhStatus::Ok);
  CHECK(a.mu==doctest::Approx(0.39833835608124346).epsilon(1e-11));
  CHECK(a.sigma==doctest::Approx(1.9617855117545622).epsilon(1e-11));
  CHECK(a.g==doctest::Approx(0.35).epsilon(1e-11));
  CHECK(a.logLik==doctest::Approx(-16.328055426550492).epsilon(1e-11));
  std::vector<double> mirrored;
  for (double y:v) mirrored.push_back(10-8*y);
  const auto b=c::gandh_mle(mltest::as_span(mirrored),NAN,NAN,-.35,.2);
  REQUIRE(b.status==c::GandhStatus::Ok);
  CHECK(b.mu==doctest::Approx(10-8*a.mu).epsilon(1e-10));
  CHECK(b.sigma==doctest::Approx(8*a.sigma).epsilon(1e-10));
  CHECK(b.g==doctest::Approx(-a.g).epsilon(1e-10));
  CHECK(c::gandh_mle(x,.25).status==c::GandhStatus::Unbounded);
  CHECK(c::gandh_mle(x,NAN,0).status==c::GandhStatus::InvalidArgument);
  CHECK(c::gandh_mle(x,NAN,NAN,.35,-.2).status==c::GandhStatus::InvalidArgument);
  CHECK(c::gandh_mle(x,NAN,NAN,.35,.2,1e-10,1).status==c::GandhStatus::IterationFailure);
  CHECK(c::gandh_mle(mltest::as_span(constant),NAN,NAN,.35,.2).status==c::GandhStatus::Unbounded);
  CHECK(c::gandh_mle(x,0,1,.5,0).status==c::GandhStatus::InvalidInput);
  CHECK(c::gandh_mle(x,NAN,1,NAN,0).status==c::GandhStatus::Unbounded);
  CHECK(c::gandh_mle(x,NAN,NAN,.35,6).status==c::GandhStatus::Unbounded);
  const std::vector<double> tied{1,1,2,3};
  CHECK(c::gandh_mle(mltest::as_span(tied),NAN,1,NAN,.2).status==c::GandhStatus::Unbounded);
}

TEST_CASE("gandh: data a few spacings wide end in conditioning") {
  namespace c=cppunivariate;
  const double v=-.022180805843925868;
  const std::vector<double> x{v,v,std::nextafter(v,0)};
  const auto r=c::gandh_mle(mltest::as_span(x),NAN,NAN,.35,.2);
  CHECK(c::outcome(r).reason==c::OutcomeReason::Conditioning);
}
