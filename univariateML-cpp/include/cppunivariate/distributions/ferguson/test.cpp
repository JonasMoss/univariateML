#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/ferguson/mle.hpp"
#include "cppunivariate/distributions/ferguson/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("ferguson: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("ferguson",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dferguson(x,p[0],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::pferguson(x,p[0],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qferguson(x,p[0],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rferguson(rng,p[0]);},1e-10);
}

TEST_CASE("ferguson: smooth maxima and competing cusps") {
  namespace c=cppunivariate;
  // Independent 55-digit score roots of the active smooth pieces.
  const std::vector<double> a{0},b{.2,.3,-.1},k{.1,.2},edges{-1,1};
  const auto fit=c::ferguson_mle(mltest::as_span(a));
  CHECK(fit.theta==doctest::Approx(.1340553660901163).epsilon(1e-10).scale(0));
  CHECK_FALSE(c::outcome(fit).certified);
  CHECK_FALSE(c::outcome(fit).uniqueness_known);
  const auto other=c::ferguson_mle(mltest::as_span(b));
  CHECK(other.theta==doctest::Approx(.14201889253382493).epsilon(1e-10).scale(0));
  CHECK(c::ferguson_mle(mltest::as_span(k)).theta==doctest::Approx(.2).epsilon(1e-11));
  CHECK(c::ferguson_mle(mltest::as_span(edges)).theta==1);
  CHECK(c::ferguson_mle(mltest::as_span(a),NAN,1e-10,1).status==c::FergusonStatus::Budget);
  CHECK(c::ferguson_mle(mltest::as_span(a),1.01).status==c::FergusonStatus::InvalidArgument);
  CHECK(c::ferguson_mle(mltest::as_span(edges),0).status==c::FergusonStatus::InvalidInput);
}

TEST_CASE("ferguson: widths below spacing and underflow") {
  namespace c=cppunivariate;
  namespace d=cppunivariate::distributions;
  for (double t:{.9,.999,std::nextafter(1.,0.)}) {
    const std::vector<double> v{-.2,.3,t,t};
    const auto f=c::ferguson_mle(mltest::as_span(v));
    REQUIRE(f.status==c::FergusonStatus::Ok);
    CHECK(c::outcome(f).certified);
    CHECK(f.theta==t);
    CHECK(std::isfinite(f.logLik));
    CHECK(d::dferguson(t,t,true)==doctest::Approx(std::pow(1-t,-4)-1).epsilon(1e-13));
    CHECK(d::dferguson(std::nextafter(t,0.),t,false)==doctest::Approx(t/2).epsilon(1e-13));
    CHECK(d::pferguson(t,t,false,false)==doctest::Approx((1-t)*(1+t)/2).epsilon(1e-13).scale(0));
    CHECK(d::qferguson((1+t*t)/2,t,true,false)==t);
    CHECK(d::qferguson(.5,t,true,false)==doctest::Approx((1-t)/t).epsilon(1e-13).scale(0));
  }
  const std::vector<double> repeats{.91,.91,.91,.92};
  CHECK(c::ferguson_mle(mltest::as_span(repeats)).theta==.91);
  CHECK(d::qferguson(.5,0,true,false)==0);
  CHECK(d::qferguson(.5,1,true,false)==0);
  CHECK(d::dferguson(-1,0,true)==-INFINITY);
  CHECK(std::isnan(d::pferguson(.2,-1,false,true)));
}

TEST_CASE("ferguson: held golden and dominant free peak") {
  const auto g=mltest::load_distribution_golden("ferguson");
  const auto x=mltest::as_span(g.data);
  const auto f=cppunivariate::ferguson_mle(x,g.estimates.at("theta"));
  CHECK(f.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_ferguson));
  const auto free=cppunivariate::ferguson_mle(x);
  REQUIRE(free.status==cppunivariate::FergusonStatus::Ok);
  CHECK(free.logLik>=f.logLik);
  CHECK(free.theta==*std::max_element(g.data.begin(),g.data.end()));
}
