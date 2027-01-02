#include "cppunivariate/distributions/gk/mle.hpp"
#include "test_support.hpp"
#include <array>
#include <vector>

TEST_CASE("gk: d/p/q/r against the truth table") {
  namespace d=cppunivariate::distributions;
  mltest::check_dpqr_truth("gk",
    [](double x,const std::vector<double>& p,bool l){return d::dgk(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return d::pgk(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return d::qgk(x,p[0],p[1],p[2],p[3],t,l);},
    [](d::StdRng<>& rng,const std::vector<double>& p){return d::rgk(rng,p[0],p[1],p[2],p[3]);});
}

TEST_CASE("gk: conditional golden and all hold patterns") {
  namespace c=cppunivariate;
  const auto data=mltest::load_distribution_golden("gk");
  const auto x=mltest::as_span(data.data);
  const std::array<double,4> theta{{data.estimates.at("mu"),data.estimates.at("sigma"),
                                   data.estimates.at("g"),data.estimates.at("k")}};
  for (int mask=0;mask<16;++mask) {
    CAPTURE(mask);
    const auto hold=[&](int j) {return mask & (1<<j) ? theta[j] : NAN;};
    const auto fit=c::gk_mle(x,hold(0),hold(1),hold(2),hold(3));
    if (mask==0 || mask==4) {
      CHECK(fit.status==c::GkStatus::Unbounded);
      CHECK(c::outcome(fit).reason==c::OutcomeReason::Unbounded);
      continue;
    }
    REQUIRE(fit.status==c::GkStatus::Ok);
    CHECK(c::outcome(fit).certified==(mask==15));
    CHECK(c::outcome(fit).uniqueness_known==(mask==15));
    const std::array<double,4> actual{{fit.mu,fit.sigma,fit.g,fit.k}};
    for (int i=0;i<4;++i) {
      if (mask & (1<<i)) CHECK(actual[i]==theta[i]);
      if (mask==8) CHECK(actual[i]==doctest::Approx(theta[i]).epsilon(1e-10).scale(0));
    }
    CHECK(fit.logLik>=data.logLik-1e-8);
    if (mask==8) CHECK(fit.logLik==doctest::Approx(data.logLik).epsilon(1e-10));
  }
}

TEST_CASE("gk: shape limits, normal identity and both log tails") {
  namespace d=cppunivariate::distributions;
  for (bool lower:{false,true}) {
    for (double lp:{-.01,-2.,-800.,-10000.}) {
      const double x=d::qgk(lp,-1,2,.35,.01,lower,true);
      CHECK(x==-d::qgk(lp,1,2,-.35,.01,!lower,true));
      CHECK(d::pgk(x,-1,2,.35,.01,lower,true)==doctest::Approx(lp).epsilon(1e-11));
      CHECK(d::dgk(x,-1,2,.35,.01,true)==d::dgk(-x,1,2,-.35,.01,true));
      CHECK(d::qgk(lp,-1,2,0,0,lower,true)==d::qnorm(lp,-1,2,lower,true));
    }
    CHECK(d::pgk(2,-1,2,0,0,lower,true)==d::pnorm(2,-1,2,lower,true));
  }
  CHECK(d::dgk(2,-1,2,0,0,true)==d::dnorm(2,-1,2,true));
  CHECK(d::qgk(0,-1,2,.2,.2,true,false)==-INFINITY);
  CHECK(d::qgk(1,-1,2,.2,.2,true,false)==INFINITY);
  CHECK(std::isnan(d::dgk(2,-1,0,.35,.2,true)));
  CHECK(std::isnan(d::qgk(1.1,-1,2,.35,.2,true,false)));
  CHECK(std::isnan(d::pgk(2,-1,2,.35,-.1,true,false)));
  const double q=d::qgk(.115,0,1,2,0,true,false);
  CHECK(d::pgk(q,0,1,2,0,true,false)==doctest::Approx(.115).epsilon(1e-13));
}

TEST_CASE("gk: conditional reference, reflection, stops and controls") {
  namespace c=cppunivariate;
  const std::vector<double> v{-3,-1,0,.25,1,2,6},constant{2,2,2};
  const auto x=mltest::as_span(v);
  const auto n=c::gk_mle(x,NAN,NAN,0,0);
  REQUIRE(n.status==c::GkStatus::Ok);
  CHECK(n.logLik==c::norm_mle(x).logLik);
  CHECK(c::outcome(n).certified);
  // An independent solution of the score at 50 digits gives a local peak at
  // -16.05401. A skew of a million with the median next to 0.25 does better.
  const double peak=-16.054010447346183;
  double at_peak=0;
  for (double y:v) at_peak+=c::distributions::dgk(y,0.38890557879972354,1.9765566851171248,
                                                 0.4119194561730548,.2,true);
  CHECK(at_peak==doctest::Approx(peak).epsilon(1e-12));
  const auto far=c::g_transform::shoulder({v.begin(),v.end()},{{NAN,NAN,NAN,.2}},{{true,true,true,false}},1e6);
  CHECK(7*double(far.value)>peak+.05);
  CHECK(c::gk_mle(x,NAN,NAN,NAN,.2).status==c::GkStatus::Unresolved);
  // A longer sample keeps its interior maximum. Reflect and rescale it.
  const auto golden=mltest::load_distribution_golden("gk");
  const auto a=c::gk_mle(mltest::as_span(golden.data),NAN,NAN,NAN,.2);
  REQUIRE(a.status==c::GkStatus::Ok);
  std::vector<double> mirrored;
  for (double y:golden.data) mirrored.push_back(10-8*y);
  const auto b=c::gk_mle(mltest::as_span(mirrored),NAN,NAN,NAN,.2);
  REQUIRE(b.status==c::GkStatus::Ok);
  CHECK(b.mu==doctest::Approx(10-8*a.mu).epsilon(1e-10));
  CHECK(b.sigma==doctest::Approx(8*a.sigma).epsilon(1e-10));
  CHECK(b.g==doctest::Approx(-a.g).epsilon(1e-10));
  CHECK(c::gk_mle(x,.25).status==c::GkStatus::Unbounded);
  CHECK(c::gk_mle(x,NAN,0).status==c::GkStatus::InvalidArgument);
  CHECK(c::gk_mle(x,NAN,NAN,.35,-.2).status==c::GkStatus::InvalidArgument);
  CHECK(c::gk_mle(x,NAN,NAN,.35,.2,1e-10,1).status==c::GkStatus::IterationFailure);
  CHECK(c::gk_mle(mltest::as_span(constant),NAN,NAN,.35,.2).status==c::GkStatus::Unbounded);
  const auto flat=c::gk_mle(mltest::as_span(constant),NAN,1,NAN,.2);
  CHECK(flat.status==c::GkStatus::Unattained);
  CHECK(c::outcome(flat).reason==c::OutcomeReason::Unattained);
}

TEST_CASE("gk: compressed shoulder improves on the median-based local peak") {
  // The median and zero-skew starts settle at log likelihood -49.605.
  // The octile match reaches a separate mode above the generating law.
  const std::vector<double> v{
    -3.537,-2.728,-2.410,-2.283,-2.094,-1.821,-1.642,-1.360,-1.306,-1.271,
    -.944,-.859,-.793,-.744,-.634,-.563,-.538,-.448,-.407,-.345,
    -.213,-.199,-.138,-.115,-.098,-.078,-.053,.038,.046,.080,
    .122,.147,.170,.178,.204,.258,.307,.310,.338,.350,
    .354,.359,.364,.366,.373,.392,.401,.418,.490,.560};
  const auto x=mltest::as_span(v);
  const auto a=cppunivariate::gk_mle(x,NAN,NAN,NAN,0);
  REQUIRE(a.status==cppunivariate::GkStatus::Ok);
  CHECK(a.logLik>cppunivariate::gk_mle(x,0,1,-2,0).logLik);
  CHECK(a.logLik> -45.923);
  CHECK_FALSE(cppunivariate::outcome(a).certified);
}

TEST_CASE("gk: small samples with the maximum at a large skew") {
  namespace c=cppunivariate;
  // Independent maximization over the two normal coordinates and the skew.
  const std::vector<double> two{0,1},tie{0,0,1};
  const auto a=c::gk_mle(mltest::as_span(two),NAN,NAN,NAN,.2);
  REQUIRE(a.status==c::GkStatus::Ok);
  CHECK(a.logLik==doctest::Approx(1.6434950483102).epsilon(1e-9));
  const auto b=c::gk_mle(mltest::as_span(tie),NAN,NAN,NAN,.2);
  REQUIRE(b.status==c::GkStatus::Ok);
  CHECK(b.logLik==doctest::Approx(5.3051127322203).epsilon(1e-9));
}
